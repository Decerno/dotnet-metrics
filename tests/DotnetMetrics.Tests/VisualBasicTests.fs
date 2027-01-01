module DotnetMetrics.Tests.VisualBasicTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let vb (source: string) = Core.analyzeSource "Sample.vb" source

let sample = """Imports Shop.Billing

Namespace Shop.Orders
    Public Class OrderService
        ' a comment line
        Public Function Classify(x As Integer, flag As Boolean) As Integer
            If x > 10 AndAlso flag Then
                Return 1
            ElseIf x > 5 Then
                For i = 0 To x
                    If i = 3 Then Return 2
                Next
            End If
            Select Case x
                Case 0
                    Return 0
                Case 1
                    Return 1
                Case Else
                    Return 3
            End Select
        End Function

        Private Function Unused() As Integer
            Return 42
        End Function

        Private _name As String

        Public Property Name As String
            Get
                Return If(_name, "none")
            End Get
            Set(value As String)
                _name = value
            End Set
        End Property
    End Class
End Namespace
"""

let lintSample = """Imports System
Class C
    Async Sub Fire()
    End Sub
    Sub Run(items As Integer())
        Try
            Run(items)
        Catch ex As Exception
        End Try
        Try
            Run(items)
        Catch ex As Exception
            Throw ex
        End Try
        If items.Count() > 0 Then GC.Collect()
        Dim s = ""
        For Each i In items
            s &= "x"
        Next
    End Sub
End Class
"""

[<Tests>]
let tests =
    testList "visual basic" [
        test "decisions and cognitive complexity" {
            let f = vb sample |> unitNamed "Classify"
            Check.equal f.Cyclomatic 8 "If, AndAlso, ElseIf, For, If, two cases other than Case Else"
            Check.equal f.Cognitive 9 "If+AndAlso, ElseIf, For nested 1, If nested 2, Select Case"
            Check.equal f.Nesting 3 ""
            Check.equal f.Params 2 ""
            Check.equal f.Name "OrderService.Classify" ""
            Check.equal (f.Line, f.EndLine) (6, 22) ""
        }
        test "an argument in parentheses of its own is passed a copy, so syntax doesn't take it for written to" {
            let source = "Module M\n    Sub Bump(ByRef n As Integer)\n    End Sub\n    Sub Use(n As Integer)\n        Bump(n)\n        Bump((n))\n        Bump(((n)))\n        Bump((n) + 1)\n    End Sub\nEnd Module\n"
            let guesses = VisualBasic.byRefGuesses ((Microsoft.CodeAnalysis.VisualBasic.VisualBasicSyntaxTree.ParseText source).GetRoot ())
            Check.equal (guesses |> List.map (fun (at, written) -> at.Line, written)) [ 5, true; 6, false; 7, false; 8, true ] "only the argument's own parentheses"
        }
        test "properties are units" {
            let p = vb sample |> unitNamed "Name"
            Check.equal p.Kind.Label "property" ""
            Check.equal p.Cyclomatic 2 "If(a, b) is a decision"
        }
        test "file facts" {
            let file = vb sample
            Check.equal file.Language.Id "vb" ""
            Check.equal file.Namespaces [ "Shop.Orders" ] ""
            Check.equal file.Imports [ "Shop.Billing" ] ""
            Check.equal file.Declares [ "OrderService" ] ""
            Check.equal file.Loc.Cloc 1 ""
            Check.isTrue (unitNamed "Unused" file).Private ""
            Check.isFalse (unitNamed "Classify" file).Private "members are Public by default"
        }
        test "lint findings" {
            let rules = ruleNames (vb lintSample) |> List.sort
            Check.equal rules [ "async-void"; "count-for-any"; "empty-catch"; "gc-collect"; "rethrow-caught"; "string-concat-in-loop" ] ""
        }
        test "tests and event handlers" {
            let file = vb "Class T\n    <Fact> Public Sub Works()\n    End Sub\n    Private Sub OnClick(sender As Object, e As EventArgs) Handles Button1.Click\n    End Sub\nEnd Class\n"
            Check.equal (unitNamed "Works" file).Kind.Label "test" ""
            Check.isTrue (unitNamed "OnClick" file).Pinned "a handler is called by its event"
        }
        test "ignore markers in VB comments" {
            let file = vb "Class A\n    ' dotnet-metrics:ignore cyclomatic\n    Sub M()\n    End Sub\nEnd Class\n"
            Check.equal (file.Ignores |> List.map (fun m -> m.Lines.FromLine, m.Lines.ToLine, m.Rules)) [ 3, 4, Some (set [ "cyclomatic" ]) ] ""
        }
        test "+= in a loop is string concatenation only when it adds a string" {
            let rules body = ruleNames (vb ("Class A\n    Sub F(xs As Integer())\n        Dim n = 0\n        Dim s = \"\"\n        For Each x In xs\n            " + body + "\n        Next\n    End Sub\nEnd Class\n"))
            Check.isEmpty (rules "n += \"abc\".Length") "an Integer added to"
            Check.isEmpty (rules "n += F(\"abc\")") "a call that takes a string"
            Check.equal (rules "s += \"x\"") [ "string-concat-in-loop" ] ""
            Check.equal (rules "s += x & \",\"") [ "string-concat-in-loop" ] ""
            Check.equal (rules "s &= \"x\"") [ "string-concat-in-loop" ] ""
        }
        test "public Functions are checked for doc comments" {
            let rules = ruleNames (vb "Class A\n    Public Function F() As Integer\n        Return 1\n    End Function\n    ''' <summary>Documented.</summary>\n    Public Function G() As Integer\n        Return 1\n    End Function\nEnd Class\n")
            Check.equal rules [ "missing-docstring" ] ""
        }
        test "count-for-any in every spelling of more than none" {
            for cond in [ "xs.Count() > 0"; "0 < xs.Count()"; "xs.Count() >= 1"; "1 <= xs.Count()"; "xs.Count() <> 0"; "0 <> xs.Count()"; "xs.Count() = 0" ] do
                let rules = ruleNames (vb ("Class A\n    Function F(xs As Integer()) As Boolean\n        Return " + cond + "\n    End Function\nEnd Class\n"))
                Check.equal rules [ "count-for-any" ] cond
            for cond in [ "xs.Count() > 1"; "xs.Count() >= 0"; "xs.Count() < 0" ] do
                Check.isEmpty (vb ("Class A\n    Function F(xs As Integer()) As Boolean\n        Return " + cond + "\n    End Function\nEnd Class\n")).Lints cond
        }
        test "VB lints and pins ignore case" {
            let file = vb "Class A\n    Shared Sub main()\n    End Sub\n    <fact> Sub T()\n    End Sub\n    <xunit.factattribute> Sub U()\n    End Sub\n    Sub F(xs As Integer(), t As Task)\n        If xs.count() > 0 Then t.wait()\n        t.getawaiter().getresult()\n    End Sub\nEnd Class\n"
            Check.isTrue (unitNamed "main" file).Pinned "main is Main"
            Check.equal (unitNamed "T" file).Kind.Label "test" "<fact> is <Fact>"
            Check.equal (unitNamed "U" file).Kind.Label "test" "<xunit.factattribute> is <Fact>"
            Check.equal (ruleNames file |> List.sort) [ "blocking-wait"; "blocking-wait"; "count-for-any" ] ""
        }
        test "same shape as other names compresses alike" {
            let a = vb "Class A\n    Function F(x As Integer) As Integer\n        Dim y = x + 1\n        Return y * 2\n    End Function\nEnd Class\n" |> unitNamed "F"
            let b = vb "Class B\n    Function G(q As Integer) As Integer\n        Dim w = q + 1\n        Return w * 2\n    End Function\nEnd Class\n" |> unitNamed "G"
            Check.equal a.Tokens b.Tokens ""
        }
        test "VB names match whatever their case" {
            let source = "Class A\n    Private Function Helper() As Integer\n        Return 1\n    End Function\n    Private Function Stale() As Integer\n        Return 2\n    End Function\n    Public Function Run() As Integer\n        Return HELPER()\n    End Function\nEnd Class\n"
            let r = Core.analyzeFiles [ "A.vb", source ] Core.defaultOptions
            Check.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "A.Stale" ] "HELPER() calls Helper"
            let helper = r.Files.Head |> unitNamed "Helper"
            Check.equal (helper.CallCounts |> Option.map _.FanIn) (Some 1) ""
        }
        test "generated VB is left out by its header comment or its name" {
            let r =
                Core.analyzeFiles
                    [ "Tick.vb", "' <auto-generated/>\nModule M\nEnd Module\n"
                      "Rem.vb", "REM <auto-generated/>\nModule R\nEnd Module\n"
                      "RemTab.vb", "Rem\t<auto-generated/>\nModule T\nEnd Module\n"
                      "View.g.i.vb", "Module V\nEnd Module\n"
                      "Hand.vb", "Module H\n    Const Banner = \"' <auto-generated/>\"\nEnd Module\n" ]
                    Core.defaultOptions
            Check.equal (r.Files |> List.map _.Path) [ "Hand.vb" ] ""
            Check.equal r.LeftOut.Generated (Map [ "*.g.i.vb", 1; "<auto-generated> header", 3 ]) ""
        }
        test "a VB EF Core migration is left out" {
            let migration =
                "Imports Microsoft.EntityFrameworkCore.Migrations\n\nNamespace Migrations\n    Partial Public Class AddUsers\n        Inherits Migration\n\n        Protected Overrides Sub Up(migrationBuilder As MigrationBuilder)\n            migrationBuilder.DropTable(name:=\"Old\")\n        End Sub\n    End Class\nEnd Namespace\n"
            let hand = "Public Class Seeder\n    Public Sub Up(builder As MigrationBuilder)\n    End Sub\nEnd Class\n"
            let r = Core.analyzeFiles [ "20240101120000_AddUsers.vb", migration; "Seeder.vb", hand ] Core.defaultOptions
            Check.equal (r.Files |> List.map _.Path) [ "Seeder.vb" ] ""
            Check.equal r.LeftOut.Generated (Map [ "EF Core migration", 1 ]) ""
        }
        test "C# names still match only as written" {
            let source = "class A\n{\n    private int Helper() => 1;\n    public int Run() => helper();\n}\n"
            let r = Core.analyzeFiles [ "A.cs", source ] Core.defaultOptions
            Check.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "A.Helper" ] "helper() is another name in C#"
        }
        test "VB code calls into C# whatever the case" {
            let r =
                Core.analyzeFiles
                    [ "Tax.cs", "namespace Shop;\npublic static class Tax { public static decimal Apply(decimal n) => n; }"
                      "Invoice.vb", "Imports shop\nNamespace Billing\n    Public Class Invoice\n        Public Function Total(n As Decimal) As Decimal\n            Return TAX.apply(n)\n        End Function\n    End Class\nEnd Namespace\n" ]
                    Core.defaultOptions
            Check.equal r.Edges [ "Invoice.vb", "Tax.cs" ] "Imports shop reaches namespace Shop"
            let apply = r.Files |> List.find (fun f -> f.Path = "Tax.cs") |> unitNamed "Apply"
            Check.equal (apply.CallCounts |> Option.map _.FanIn) (Some 1) ""
            Check.equal (r.Cleanup.UnusedPublic |> List.map _.Name) [ "Invoice.Total" ] "apply counts as a use of Apply; nothing calls Total"
        }
        test "a project mixing VB and C# couples across languages" {
            let r =
                Core.analyzeFiles
                    [ "Tax.cs", "namespace Shop;\npublic static class Tax { public static decimal Apply(decimal n) => n; }"
                      "Invoice.vb", "Namespace Shop\n    Public Class Invoice\n        Public Function Total(n As Decimal) As Decimal\n            Return Tax.Apply(n)\n        End Function\n    End Class\nEnd Namespace\n" ]
                    Core.defaultOptions
            Check.equal r.Edges [ "Invoice.vb", "Tax.cs" ] ""
            let apply = r.Files |> List.find (fun f -> f.Path = "Tax.cs") |> unitNamed "Apply"
            Check.equal (apply.CallCounts |> Option.map _.FanIn) (Some 1) ""
        }
        test "a new exception thrown in a Catch passes on the caught one" {
            let rules handler = ruleNames (vb ("Imports System\nClass A\n    Sub F()\n        Try\n            F()\n        " + handler + "\n        End Try\n    End Sub\nEnd Class\n"))
            for handler in
                [ "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\")"
                  "Catch\n            Throw New InvalidOperationException(\"x\")"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(ex.Message)"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(ex.ToString())"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\" & ex.ToString)"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\") With {.Source = ex.Source}" ] do
                Check.equal (rules handler) [ "throw-without-inner" ] handler
            for handler in
                [ "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\", EX)"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(ex.Message, CType(ex, Exception))"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\", DirectCast((ex), Exception))"
                  "Catch ex As Exception\n            Throw New Wrapper With {.Inner = ex}"
                  "Catch ex As Exception\n            Throw New InvalidOperationException(\"x\", Wrap(ex))"
                  "Catch ex As Exception\n            Throw New AggregateException(New Exception() {ex})"
                  "Catch ex As Exception\n            Throw New AggregateException({ex})"
                  "Catch ex As Exception\n            Throw"
                  "Catch ex As Exception\n            Dim f As Action = Sub() Throw New InvalidOperationException(\"x\")" ] do
                Check.isEmpty (rules handler) handler
            Check.equal (rules "Catch ex As Exception\n            Throw ex") [ "rethrow-caught" ] "rethrow-caught alone"
        }
        test "a condition with four logical operators is complex" {
            let lints body = (vb ("Class A\n    Function F(a As Boolean, b As Boolean, c As Boolean, d As Boolean, e As Boolean, xs As Integer()) As Integer\n        " + body + "\n        Return 0\n    End Function\nEnd Class\n")).Lints
            let findings body = lints body |> List.map (fun l -> l.Rule.Key, l.Line, l.Message)
            let parameters = "interchangeable-parameters", 2, "Consecutive parameters of the same primitive type are easy to swap. Consider named fields or distinct types"
            let condition line = "complex-condition", line, "Condition with 4 logical operators: split it or name its parts"
            let four = "a AndAlso b OrElse c And d Or e"
            for body, line in
                [ $"If {four} Then Return 1", 3
                  $"If {four} Then\n            Return 1\n        End If", 3
                  $"If a Then\n        ElseIf {four} Then\n        End If", 4
                  $"While {four}\n        End While", 3
                  $"Do Until {four}\n        Loop", 3
                  $"Do\n        Loop While {four}", 4
                  $"Dim n = If({four}, 1, 2)", 3 ] do
                Check.equal (findings body) [ parameters; condition line ] body
            for body in
                [ "If a AndAlso b OrElse c AndAlso d Then Return 1"
                  "If a AndAlso Array.Exists(xs, Function(x) x > 0 AndAlso b OrElse c AndAlso d) Then Return 1"
                  "Dim ok = a AndAlso b OrElse c AndAlso d OrElse e" ] do
                Check.equal (findings body) [ parameters ] body
        }
        test "a run of comments that reads as code is commented-out code" {
            let lints (comments: string list) =
                let body = comments |> List.map (fun c -> "        " + c + "\n") |> String.concat ""
                (vb ("Class A\n    Sub F()\n" + body + "        G()\n    End Sub\nEnd Class\n")).Lints |> List.map (fun l -> l.Rule.Key, l.Line)
            Check.equal (lints [ "' Dim total = Compute()"; "' If total > 0 Then"; "'     Send(total)"; "' End If" ]) [ "commented-out-code", 3 ] "one finding per run"
            for code in [ "' Console.WriteLine(total)"; "' total = 0"; "REM Return Compute()"; "' If ready Then"; "' Next" ] do
                Check.equal (lints [ code ]) [ "commented-out-code", 3 ] code
            for prose in
                [ "' If the cache is cold, reload it"
                  "' Return early when there is nothing to send"
                  "' Call it once (it is slow)"
                  "' See Send(total) for details."
                  "' TODO: retry" ] do
                Check.isEmpty (lints [ prose ]) prose
            Check.isEmpty (vb "Class A\n    ''' <summary>Send(total)</summary>\n    Sub F()\n        G() ' Send(total)\n    End Sub\nEnd Class\n").Lints "doc and trailing comments"
        }
    ]

module DotnetMetrics.Tests.DesignLintTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private positional path source =
    Core.analyzeFiles [ path, source ] Core.defaultOptions
    |> findings "positional-boolean"
    |> List.sort

let private interchangeable path source =
    Core.analyzeFiles [ path, source ] Core.defaultOptions
    |> findings "interchangeable-parameters"
    |> List.sort

let private sentinelOptions =
    let levels = Lint.parseLevels (Map.ofList [ "sentinel-value", "warning" ]) |> Result.defaultValue Map.empty
    { Core.defaultOptions with Linters = levels }

let private correlatedOptions =
    let levels = Lint.parseLevels (Map.ofList [ "correlated-booleans", "warning" ]) |> Result.defaultValue Map.empty
    { Core.defaultOptions with Linters = levels }

let private optionalOptions =
    let levels = Lint.parseLevels (Map.ofList [ "dependent-optionals", "warning" ]) |> Result.defaultValue Map.empty
    { Core.defaultOptions with Linters = levels }

let private resolutionOptions =
    let levels = Lint.parseLevels (Map.ofList [ "redundant-resolution", "warning" ]) |> Result.defaultValue Map.empty
    { Core.defaultOptions with Linters = levels }

[<Tests>]
let tests =
    testList "design lints" [
        for root, same, other, escaped in
            [ "this", "this", "base", "@this"
              "base", "base", "this", "@base"
              "Me", "me", "MyClass", "[Me]"
              "MyClass", "MYCLASS", "MyBase", "[MyClass]"
              "MyBase", "mybase", "Me", "[MyBase]" ] do
            let sample receiver =
                match root with
                | "this" | "base" ->
                    "A.cs", $"class A : B {{
    int F() => {root}.rank ?? 0;
    int G() => {receiver}.rank ?? 0;
    bool H() => {root}.Kind == ResolveKind({receiver}.Name);
}}"
                | _ ->
                    "A.vb", $"Class A
    Inherits B
    Function F() As Integer
        Return If({root}.Rank, 0)
    End Function
    Function G() As Integer
        Return If({receiver}.rank, 0)
    End Function
    Function H() As Boolean
        Return {root}.Kind = ResolveKind({receiver}.Name)
    End Function
End Class"
            let sites rule options receiver = Core.analyzeFiles [ sample receiver ] options |> findings rule
            test ("sentinel-value matches only the same instance root " + root) {
                Check.isEmpty (sites "sentinel-value" sentinelOptions other) other
                Check.isEmpty (sites "sentinel-value" sentinelOptions escaped) escaped
                Check.equal (sites "sentinel-value" sentinelOptions same |> List.length) 2 same
            }
            test ("redundant-resolution matches only the same instance root " + root) {
                Check.isEmpty (sites "redundant-resolution" resolutionOptions other) other
                Check.isEmpty (sites "redundant-resolution" resolutionOptions escaped) escaped
                Check.equal (sites "redundant-resolution" resolutionOptions same |> List.length) 1 same
            }
        test "redundant-resolution reports a classifier beside the stored classification" {
            let sites path code = Core.analyzeFiles [ path, code ] resolutionOptions |> findings "redundant-resolution"
            Check.equal (sites "A.cs" "class A { bool F(Item item) => item.Kind ==\nRules.ResolveKind((item.Name)); }")
                [ 2, 1 ] "C#"
            Check.equal (sites "A.vb" "Class A\nFunction F(item As Item) As Boolean\nReturn parseStatus(item.Code) = ITEM.status\nEnd Function\nEnd Class")
                [ 3, 8 ] "VB"
            Check.equal (sites "A.fs" "module A\nlet f p = p.Item.Role, Rules.classifyRole p.Item.Text")
                [ 2, 24 ] "F#"
        }
        test "redundant-resolution follows wrapped F# classifiers" {
            let code = "module A\nlet f i = i.Kind, (resolveKind) i.Name\nlet g i = i.Kind, (i.Name |> ((resolveKind)))"
            Check.equal (Core.analyzeFiles [ "A.fs", code ] resolutionOptions |> findings "redundant-resolution" |> List.sort)
                [ 2, 20; 3, 32 ] "F#"
        }
        test "redundant-resolution skips writes, unrelated receivers and repeated calls alone" {
            for path, code in
                [ "A.cs", "class A { void F(Item i) { i.Kind = ResolveKind(i.Name); } bool G(Item i, Item j) => i.Kind == ResolveKind(j.Name); }"
                  "A.vb", "Class A\nSub F(i As Item)\ni.Kind = ResolveKind(i.Name)\nEnd Sub\nFunction G(i As Item) As Kind\nReturn i.Kind\nEnd Function\nEnd Class"
                  "A.fs", "module A\nlet f i = resolveKind i.Name, resolveKind i.Name\nlet g i = i.Kind, parseStatus i.Name, resolveKind i.Kind, getKind i.Name" ] do
                Check.isEmpty (Core.analyzeFiles [ path, code ] resolutionOptions |> findings "redundant-resolution") path
        }
        for label, path, code in
            [ "F# calls", "A.fs", "module A\nlet f (i: Item) = i.Kind(), resolveKind i.Name\nlet g (i: Item) = (() |> i.Kind), resolveKind i.Name"
              "F# writes", "A.fs", "module A\nlet f (i: Item) = i.Kind <- resolveKind i.Name"
              "F# parenthesized writes", "A.fs", "module A\nlet f (i: Item) = (i.Kind) <- resolveKind i.Name"
              "F# nameof", "A.fs", "module A\nlet f (i: Item) = nameof(i.Kind), resolveKind i.Name"
              "VB AddressOf", "A.vb", "Class A\nFunction F(i As Item) As String\nDim callback As Action = AddressOf i.Kind\nReturn ResolveKind(i.Name)\nEnd Function\nEnd Class"
              "VB parenthesized calls", "A.vb", "Class A\nFunction F(i As Item) As String\nCall ((i.Kind))()\nReturn ResolveKind(i.Name)\nEnd Function\nEnd Class"
              "C# parenthesized calls", "A.cs", "class A { string F(Item i) { ((i.Kind))(); return ResolveKind(i.Name); } }"
              "VB NameOf", "A.vb", "Class A\nFunction F(i As Item) As String\nReturn NameOf(i.Kind) & ResolveKind(i.Name)\nEnd Function\nEnd Class"
              "C# nameof", "A.cs", "class A { string F(Item i) => nameof(i.Kind) + ResolveKind(i.Name); }" ] do
            test ("redundant-resolution skips " + label) {
                Check.isEmpty (Core.analyzeFiles [ path, code ] resolutionOptions |> findings "redundant-resolution") label
            }
        test "redundant-resolution counts parenthesized argument reads" {
            for path, code in
                [ "A.cs", "class A { string F(Item i) { Log((i.Kind));\nreturn ResolveKind(i.Name); } }"
                  "A.vb", "Class A\nFunction F(i As Item) As String\nLog((i.Kind))\nReturn ResolveKind(i.Name)\nEnd Function\nEnd Class" ] do
                Check.equal (Core.analyzeFiles [ path, code ] resolutionOptions |> findings "redundant-resolution" |> List.length) 1 path
        }
        test "redundant-resolution defaults off and honors ignores and levels" {
            let code = "module A\nlet f i =\n    let x = i.Kind\n    // dotnet-metrics:ignore redundant-resolution\n    let y = resolveKind i.Name\n    x, y, (i.Name |> classifyKind)"
            let report opts = Core.analyzeFiles [ "A.fs", code ] opts
            Check.isEmpty (report Core.defaultOptions |> findings "redundant-resolution") "default"
            Check.equal ((report resolutionOptions).Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level))
                [ "redundant-resolution", 6, LintLevel.Warning ] "visible classifier"
        }
        test "dependent-optionals links joint presence checks across functions" {
            let sites path code = Core.analyzeFiles [ path, code ] optionalOptions |> findings "dependent-optionals" |> List.sort
            Check.equal (sites "A.cs" "class A { int? x, y; bool F() =>\nx.HasValue && this.y.HasValue; bool G() =>\ny is null || x != null; }")
                [ 2, 1; 3, 1 ] "C#"
            Check.equal (sites "A.vb" "Class A\nFunction F(p As Pair) As Boolean\nReturn p.X.HasValue AndAlso p.Y.HasValue\nEnd Function\nFunction G(p As Pair) As Boolean\nReturn P.y Is Nothing OrElse P.x IsNot Nothing\nEnd Function\nEnd Class")
                [ 3, 8; 6, 8 ] "VB"
            Check.equal (sites "A.fs" "module A\ntype Pair = { X: int option; Y: int option }\nlet f p = p.X.IsSome && p.Y.IsSome\nlet g p = Option.isNone p.Y || Option.isNone p.X")
                [ 3, 11; 4, 11 ] "F#"
        }
        test "dependent-optionals links optional initializers and checks and defaults off" {
            for path, code in
                [ "A.cs", "class A { A F() => new A { X = null, Y = null }; bool G(A p) => p.Y is not null && p.X != null; }"
                  "A.vb", "Class A\nFunction F() As A\nReturn New A With {.X = Nothing, .Y = Nothing}\nEnd Function\nFunction G() As A\nReturn New A With {.y = Nothing, .x = Nothing}\nEnd Function\nEnd Class"
                  "A.fs", "module A\ntype Pair = { X: int option; Y: int option }\nlet f () = { X = Some 1; Y = Some 2 }\nlet g () = { Y = None; X = None }" ] do
                let sites opts = Core.analyzeFiles [ path, code ] opts |> findings "dependent-optionals"
                Check.isEmpty (sites Core.defaultOptions) path
                Check.equal (sites optionalOptions |> List.length) 2 path
        }
        test "dependent-optionals excludes ordinary fields, mixed receivers, parameters and one owner" {
            let code = "class A { bool F(A p, A q) => p.X.HasValue && q.Y.HasValue; bool G(A p) => (p.X.HasValue && p.Y.HasValue) || (p.Y == null && p.X == null); bool H(int? X, int? Y) => X.HasValue && Y.HasValue; A I() => new A { X = 1, Y = 2 }; }"
            Check.isEmpty (Core.analyzeFiles [ "A.cs", code ] optionalOptions |> findings "dependent-optionals") "unrelated"
        }
        test "dependent-optionals links negated checks across files" {
            let code = [ "A.cs", "class A { bool F(Pair p) =>\n!p.X.HasValue || !p.Y.HasValue; }"
                         "B.cs", "class B { bool G(Pair p) =>\np.Y.HasValue && p.X.HasValue; }" ]
            Check.equal (Core.analyzeFiles code optionalOptions |> findings "dependent-optionals") [ 2, 1; 2, 1 ] "cross-file"
        }
        test "dependent-optionals distinguishes receivers and written types and skips very large initializers" {
            let fields = [ 1 .. 33 ] |> List.map (sprintf "X%d = null") |> String.concat ", "
            let source =
                "class C { bool F(A p) => !p.X.HasValue || !p.Y.HasValue; bool G(A q) => q.X.HasValue && q.Y.HasValue; " +
                "A H() => new A { First = null, Last = null }; B I() => new B { First = null, Last = null }; " +
                "A J() => new A { " + fields + " }; A K() => new A { " + fields + " }; }"
            Check.isEmpty (Core.analyzeFiles [ "A.cs", source ] optionalOptions |> findings "dependent-optionals") "unrelated or oversized"
        }
        test "dependent-optionals honors ignores and configured level" {
            let code = "module A\ntype Pair = { X: int option; Y: int option }\n// dotnet-metrics:ignore dependent-optionals\nlet f p = p.X.IsSome && p.Y.IsSome\nlet g p = p.Y.IsNone || p.X.IsNone"
            let report = Core.analyzeFiles [ "A.fs", code ] optionalOptions
            Check.equal (report.Lints |> List.filter (fun l -> l.Rule.Key = "dependent-optionals") |> List.map (fun l -> l.Line, l.Level)) [ 5, LintLevel.Warning ] "visible site"
        }
        test "repeated-discriminator links named cases across functions regardless of order or binding" {
            let sites files = Core.analyzeFiles files Core.defaultOptions |> findings "repeated-discriminator" |> List.sort
            Check.equal (sites [ "A.cs", "class A { int F(Status x) {\nswitch (x) { case Status.New: case Status.Open: return 1; case Status.Closed: return 0; default: return -1; } } }"
                                 "B.cs", "class B { int G(Status y) =>\ny switch { Status.Closed => 2, Status.Open or Status.New => 3, _ => 0 }; }" ])
                [ 2, 1; 2, 1 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nSub F(x As State)\nSelect Case x\nCase State.Open, State.Pending\nCase State.Closed\nEnd Select\nEnd Sub\nSub G(y As State)\nSelect Case y\nCase state.closed\nCase state.open\nCase state.pending\nEnd Select\nEnd Sub\nEnd Class" ])
                [ 3, 1; 9, 1 ] "VB"
            Check.equal (sites [ "A.fs", "module A\ntype State = Pending | Active of int | Closed\nlet f x = match x with Active n -> n | Pending | Closed -> 0\nlet g = function Closed -> 1 | Pending -> 2 | Active _ -> 3" ])
                [ 3, 11; 4, 9 ] "F#"
        }
        test "repeated-discriminator excludes small, numeric, differently qualified and single-owner sets" {
            let code = "module A\nlet f x = match x with Some _ -> true | None -> false\nlet g = function None -> 0 | Some x -> x\nlet a = function 1 -> 2 | 2 -> 3 | 3 -> 4 | _ -> 0\nlet b = function 1 -> 3 | 2 -> 2 | 3 -> 0 | _ -> 1\nlet h x = (match x with A.X -> 1 | A.Y -> 2 | A.Z -> 3), (match x with A.Z -> 4 | A.Y -> 0 | A.X -> 1)\nlet i = function B.X -> 1 | B.Y -> 2 | B.Z -> 3"
            Check.isEmpty (Core.analyzeFiles [ "A.fs", code ] Core.defaultOptions |> findings "repeated-discriminator") "unrelated"
        }
        test "repeated-discriminator links string tags and honors ignores and levels" {
            let files = [ "A.fs", "module A\n// dotnet-metrics:ignore repeated-discriminator\nlet f = function \"red\" -> 0 | \"green\" -> 1 | \"blue\" -> 2 | _ -> 3\nlet g = function \"blue\" -> 1 | \"red\" -> 2 | \"green\" -> 3 | _ -> 0" ]
            let levels = Lint.parseLevels (Map.ofList [ "repeated-discriminator", "warning" ]) |> Result.defaultValue Map.empty
            let report = Core.analyzeFiles files { Core.defaultOptions with Linters = levels }
            Check.equal (report.Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level)) [ "repeated-discriminator", 4, LintLevel.Warning ] "visible match"
        }
        test "inconsistent-boundary links strict and inclusive comparisons in either operand order" {
            let sites files = Core.analyzeFiles files Core.defaultOptions |> findings "inconsistent-boundary" |> List.sort
            Check.equal (sites [ "A.cs", "class A { bool F(int age) =>\nage >= (18); }"
                                 "B.cs", "class B { bool G(int age) =>\n18 < age; }" ])
                [ 2, 1; 2, 1 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nFunction F(age As Integer) As Boolean\nReturn age < 18\nEnd Function\nFunction G(age As Integer) As Boolean\nReturn 18 >= Age\nEnd Function\nEnd Class" ])
                [ 3, 8; 6, 8 ] "VB"
            Check.equal (sites [ "A.fs", "module A\nlet f user = user.Age > 18\nlet g user = 18 <= user.Age" ])
                [ 2, 14; 3, 14 ] "F#"
        }
        test "inconsistent-boundary compares named limits and preserves receiver names" {
            let code = "class A { bool F() =>\nitem.Depth <= Limits.MaxDepth; bool G() =>\nLimits.MaxDepth > item.Depth; bool H() =>\nother.Depth < Limits.MaxDepth; }"
            Check.equal (Core.analyzeFiles [ "A.cs", code ] Core.defaultOptions |> findings "inconsistent-boundary" |> List.sort)
                [ 2, 1; 3, 1 ] "named limit"
        }
        test "inconsistent-boundary accepts a named limit at either VB site" {
            let sites first second =
                let code = $"Class A\nFunction F(x As Integer) As Boolean\nReturn {first}\nEnd Function\nFunction G(x As Integer) As Boolean\nReturn {second}\nEnd Function\nEnd Class"
                Core.analyzeFiles [ "A.vb", code ] Core.defaultOptions |> findings "inconsistent-boundary" |> List.sort
            Check.equal (sites "x < Limits.Max" "x <= limits.max") [ 3, 8; 6, 8 ] "first site"
            Check.equal (sites "limits.max > x" "X <= Limits.Max") [ 3, 8; 6, 8 ] "second site"
        }
        test "inconsistent-boundary requires evidence of a limit and respects case-sensitive names" {
            let files =
                [ "A.vb", "Class A\nFunction F(x As Integer) As Boolean\nReturn x < other.value\nEnd Function\nFunction G(x As Integer) As Boolean\nReturn other.Value >= x\nEnd Function\nEnd Class"
                  "A.cs", "class A { bool F(int x) => x < Limits.Max; bool G(int x) => x <= Limits.MAX; }"
                  "A.fs", "module A\nlet f x = x < Limits.Max\nlet g x = x <= Limits.MAX" ]
            Check.isEmpty (Core.analyzeFiles files Core.defaultOptions |> findings "inconsistent-boundary") "unrelated names"
        }
        test "inconsistent-boundary excludes different subjects, limits, directions and trivial thresholds" {
            let source = "module A\nlet f age = age >= 18\nlet g age = 18 <= age\nlet h age = age < 18 || age > 19\nlet i other = other > 18\nlet j age = age >= 0 && age <= 1\nlet k age = age > 0 && age < 1\nlet l age = age < 50 || age <= 50"
            Check.isEmpty (Core.analyzeFiles [ "A.fs", source ] Core.defaultOptions |> findings "inconsistent-boundary") "unrelated"
        }
        test "inconsistent-boundary warns only on sites with a conflicting comparison in another function" {
            let files = [ "A.fs", "module A\nlet f age = age > 18 || age >= 18\n// dotnet-metrics:ignore inconsistent-boundary\nlet g age = age > 18" ]
            let levels options =
                (Core.analyzeFiles files options).Lints
                |> List.map (fun l -> l.Rule.Key, l.Line, l.Column, l.Level)
            Check.equal (levels Core.defaultOptions) [ "inconsistent-boundary", 2, 25, LintLevel.Warning ] "visible site"
            let info = Lint.parseLevels (Map.ofList [ "inconsistent-boundary", "info" ]) |> Result.defaultValue Map.empty
            Check.equal (levels { Core.defaultOptions with Linters = info }) [ "inconsistent-boundary", 2, 25, LintLevel.Info ] "configured level"
        }
        test "overlapping-literal-sets links comparisons and collections across functions" {
            let sites files = Core.analyzeFiles files Core.defaultOptions |> findings "overlapping-literal-sets" |> List.sort
            Check.equal (sites [ "A.fs", "module A\nlet skip dirs = List.exists (fun d -> d = \"bin\" || d = \"obj\" || d = \"packages\") dirs"
                                 "B.fs", "module B\nlet keep name link = not link && name <> \"bin\" && name <> \"obj\" && name <> \"packages\" && name <> \"node_modules\"" ])
                [ 2, 34; 2, 39 ] "F#"
            Check.equal (sites [ "A.cs", "class A { bool F(string x) =>\nx == \"a\" || x == \"b\" || x == \"c\" || x == \"d\"; string[] G() => new[]\n{ \"e\", \"b\", \"c\", \"a\" }; }" ])
                [ 2, 1; 3, 1 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nFunction F(x As String) As Boolean\nReturn x = \"a\" OrElse X = \"b\" OrElse x = \"c\"\nEnd Function\nFunction G() As String()\nReturn {\"a\", \"b\", \"c\", \"d\"}\nEnd Function\nEnd Class" ])
                [ 3, 8; 6, 8 ] "VB"
        }
        test "overlapping-literal-sets matches signed C# integers in comparisons and collections" {
            let code = "class A { bool F(int x) =>\nx == -1 || -(2) == x || x == +3 || x == -2147483648; int[] G() =>\n[-1, -2, 3, -0x8000_0000, 4]; }"
            Check.equal (Core.analyzeFiles [ "A.cs", code ] Core.defaultOptions |> findings "overlapping-literal-sets" |> List.sort)
                [ 2, 1; 3, 1 ] "signed C#"
        }
        test "overlapping-literal-sets matches signed VB integers in comparisons and collections" {
            let code = "Class A\nFunction F(x As Integer) As Boolean\nReturn x <> -1 AndAlso -(2) <> x AndAlso x <> +3\nEnd Function\nFunction G() As Integer()\nReturn {-1, -2, 3, 4}\nEnd Function\nEnd Class"
            Check.equal (Core.analyzeFiles [ "A.vb", code ] Core.defaultOptions |> findings "overlapping-literal-sets" |> List.sort)
                [ 3, 8; 6, 8 ] "signed VB"
        }
        test "overlapping-literal-sets counts -1 and 1 separately in C# and VB" {
            let sites file = Core.analyzeFiles [ file ] Core.defaultOptions |> findings "overlapping-literal-sets" |> List.sort
            Check.equal (sites ("A.cs", "class A { int[] One() => new[]\n{ -1, 0, 1 }; int[] Two() => new[]\n{ -1, 0, 1, 2 }; }"))
                [ 2, 1; 3, 1 ] "C#"
            Check.equal (sites ("B.vb", "Class B\nFunction One() As Integer()\nReturn New Integer() {-1, 0, 1}\nEnd Function\nFunction Two() As Integer()\nReturn New Integer() {-1, 0, 1, 2}\nEnd Function\nEnd Class"))
                [ 3, 22; 6, 22 ] "VB"
        }
        test "overlapping-literal-sets skips wider negated values and nonliteral operands" {
            let files =
                [ "A.cs", "class A { int[] F() => new[] {1,2,3}; long[] G() => new[] {1,2,3,-2147483648U}; int[] H(int x) => new[] {1,2,3,-x}; }"
                  "A.vb", "Class B\nFunction F() As Integer()\nReturn {1,2,3}\nEnd Function\nFunction G() As Long()\nReturn {1,2,3,-2147483648L}\nEnd Function\nEnd Class" ]
            Check.isEmpty (Core.analyzeFiles files Core.defaultOptions |> findings "overlapping-literal-sets") "not Int32 literals"
        }
        test "overlapping-literal-sets excludes identical, small, mixed and single-function sets" {
            let files = [ "A.fs", "module A\nlet f x = [\"a\";\"b\";\"c\"]\nlet g x = [\"c\";\"a\";\"b\";\"a\"]\nlet h x = [\"a\";\"b\";\"d\"]\nlet i x y = x = \"a\" || x = \"b\" || y = \"c\" || y = \"d\"\nlet j x = [1;2;3], [1;2;3;4]" ]
            Check.isEmpty (Core.analyzeFiles files Core.defaultOptions |> findings "overlapping-literal-sets") "unrelated"
        }
        test "overlapping-literal-sets applies ignores and levels once per site" {
            let files = [ "A.fs", "module A\n// dotnet-metrics:ignore overlapping-literal-sets\nlet f x = [1;2;3]\nlet g x = [|1;2;3;4|]" ]
            let levels = Lint.parseLevels (Map.ofList [ "overlapping-literal-sets", "warning" ]) |> Result.defaultValue Map.empty
            let report = Core.analyzeFiles files { Core.defaultOptions with Linters = levels }
            Check.equal (report.Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level)) [ "overlapping-literal-sets", 4, LintLevel.Warning ] "visible set"
        }
        test "duplicate-predicate links compound conditions by tokens across functions and files" {
            let sites files = Core.analyzeFiles files Core.defaultOptions |> findings "duplicate-predicate" |> List.sort
            Check.equal (sites [ "A.cs", "class A { void F() {\nif (age >= 18 && paid) Go(); } }"
                                 "B.cs", "class B { bool F() =>\nage>=18 /* adult */ && paid; }" ])
                [ 2, 1; 2, 5 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nSub F()\nIf age >= 18 AndAlso paid Then Go()\nEnd Sub\nFunction G() As Boolean\nReturn age>=18 AndAlso paid\nEnd Function\nEnd Class" ])
                [ 3, 4; 6, 8 ] "VB"
            Check.equal (sites [ "A.fs", "module A\nlet f age paid = if age >= 18 && paid then 1 else 0\nlet g age paid = age>=18 && paid" ])
                [ 2, 21; 3, 18 ] "F#"
        }
        test "duplicate-predicate links explicit F# returns with binding bodies" {
            let code = "module A\nlet f x y = async { return x && y }\nlet g x y = x && y"
            let report = Core.analyzeFiles [ "A.fs", code ] Core.defaultOptions
            Check.equal (report |> findings "duplicate-predicate" |> List.sort) [ 2, 28; 3, 13 ] "returned predicates"
        }
        test "duplicate-predicate excludes F# yield, yield! and return!" {
            let code = """module A
type Builder() =
    member _.Yield(x: bool) = x
    member _.YieldFrom(x: bool) = x
    member _.ReturnFrom(x: bool) = x
let build = Builder()
let f x y = build { yield x && y }
let g x y = build { yield! x && y }
let h x y = build { return! x && y }
let i x y = x && y"""
            Check.isEmpty (Core.analyzeFiles [ "A.fs", code ] Core.defaultOptions |> findings "duplicate-predicate") "other expressions"
        }
        test "duplicate-predicate preserves operands and excludes simple or single-function repeats" {
            for path, code in
                [ "A.cs", "class A { void F() { if (x && y) Go(); if (x && y) Stop(); if (age >= 18) Go(); } void G() { if (y && x) Go(); if (age >= 18) Go(); } }"
                  "A.vb", "Class A\nSub F()\nIf age >= 18 AndAlso paid Then Go()\nEnd Sub\nSub G()\nIf age >= 19 AndAlso paid Then Go()\nEnd Sub\nEnd Class"
                  "A.fs", "module A\nlet f s ok = s = \"a b\" && ok\nlet g s ok = s = \"ab\" && ok" ] do
                Check.isEmpty (Core.analyzeFiles [ path, code ] Core.defaultOptions |> findings "duplicate-predicate") path
        }
        test "duplicate-predicate honors levels and local ignores after linking" {
            let files = [ "A.fs", "module A\n// dotnet-metrics:ignore duplicate-predicate\nlet f x = x > 0 && x < 5\nlet g x = x > 0 && x < 5" ]
            let levels = Lint.parseLevels (Map.ofList [ "duplicate-predicate", "warning" ]) |> Result.defaultValue Map.empty
            let report = Core.analyzeFiles files { Core.defaultOptions with Linters = levels }
            Check.equal (report.Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level)) [ "duplicate-predicate", 4, LintLevel.Warning ] "visible copy"
        }
        test "correlated-booleans links same-receiver flags across functions despite order and negation" {
            let sites files = Core.analyzeFiles files correlatedOptions |> findings "correlated-booleans" |> List.sort
            Check.equal (sites [ "A.cs", "class A { bool F(State s) =>\ns.Ready && !(s.Busy); }"
                                 "B.cs", "class B { bool G(State s) =>\ns.Busy || !s.Ready; }" ])
                [ 2, 1; 2, 1 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nFunction F(s As State) As Boolean\nReturn s.Ready AndAlso Not s.Busy\nEnd Function\nFunction G(s As State) As Boolean\nReturn S.busy OrElse S.Ready\nEnd Function\nEnd Class" ])
                [ 3, 8; 6, 8 ] "VB"
            Check.equal (sites [ "A.fs", "module A\nlet f s = s.Ready && not s.Busy\nlet g s = s.Busy || s.Ready" ])
                [ 2, 11; 3, 11 ] "F#"
        }
        test "correlated-booleans recognizes declared fields and excludes shadowing parameters" {
            let code = "class A { bool ready, busy; bool F() =>\nready && !busy; bool G() =>\nthis.busy || this.ready; bool H(bool busy) =>\nready && busy; }"
            Check.equal (Core.analyzeFiles [ "A.cs", code ] correlatedOptions |> findings "correlated-booleans" |> List.sort)
                [ 2, 1; 3, 1 ] "fields"
        }
        test "correlated-booleans skips different receivers, comparisons, arguments and single owners" {
            let code = "module A\nlet a s t = s.A && t.B\nlet b s t = s.A || t.B\nlet c x y = x && y\nlet d x y = y || x\nlet e s = s.A && s.N > 1\nlet f s = s.N > 1 || s.A\nlet g s = (s.A && s.B), (s.B || s.A)\nlet h t = t.A && t.B\nlet i t = t.A || t.A\nlet j t = t.A && t.A"
            Check.isEmpty (Core.analyzeFiles [ "A.fs", code ] correlatedOptions |> findings "correlated-booleans") "unrelated"
        }
        test "correlated-booleans is off by default and honors levels and local ignores" {
            let code = "module A\nlet f s = s.A && s.B\nlet g s = s.B || s.A"
            Check.isEmpty (Core.analyzeFiles [ "A.fs", code ] Core.defaultOptions |> findings "correlated-booleans") "default"
            let report = Core.analyzeFiles [ "A.fs", code.Replace("let f", "// dotnet-metrics:ignore correlated-booleans\nlet f") ] correlatedOptions
            Check.equal (report.Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level)) [ "correlated-booleans", 4, LintLevel.Warning ] "visible pair"
        }
        test "sentinel-value links matching missing-value fallbacks across functions" {
            let sites files = Core.analyzeFiles files sentinelOptions |> findings "sentinel-value" |> List.sort
            Check.equal (sites [ "A.cs", "class A { int F(int? rank) => rank ??\n-1; }"
                                 "B.cs", "class B { int G(int? rank) => (rank) ?? (\n-1); }" ])
                [ 2, 1; 2, 1 ] "C#"
            Check.equal (sites [ "A.vb", "Class A\nFunction F(rank As Integer?) As Integer\nReturn If(rank, -1)\nEnd Function\nFunction G(rank As Integer?) As Integer\nReturn If(Rank, -1)\nEnd Function\nEnd Class" ])
                [ 3, 17; 6, 17 ] "VB"
            Check.equal (sites [ "A.fs", "module A\nlet f rank = defaultArg rank 0\nlet g rank = rank |> Option.defaultValue 0\nlet h rank = Option.defaultValue 0 rank" ])
                [ 2, 30; 3, 42; 4, 34 ] "F#"
        }
        test "sentinel-value follows wrapped F# defaulting functions" {
            let code = "module A\nlet f rank = defaultArg rank 0\nlet g rank = rank |> (Option.defaultValue 0)\nlet h rank = (Option.defaultValue 0) rank\nlet i rank = (((defaultArg) rank)) 0\nlet j rank = rank |> (((Option.defaultValue) 0))"
            Check.equal (Core.analyzeFiles [ "A.fs", code ] sentinelOptions |> findings "sentinel-value" |> List.sort)
                [ 2, 30; 3, 43; 4, 35; 5, 36; 6, 46 ] "F#"
        }
        test "sentinel-value skips ordinary comparisons, other names, different defaults and single owners" {
            let code = "class A { bool F(int? rank) => rank == 0; bool G(int? rank) => rank == 0; int H() => (a.Rank ?? 0) + (a.Rank ?? 0); int I() => b.Rank ?? 0; int J() => a.Rank ?? -1; int K() => a.Rank ?? 1; int L() => a.Rank ?? 1; }"
            Check.isEmpty (Core.analyzeFiles [ "A.cs", code ] sentinelOptions |> findings "sentinel-value") "unrelated"
        }
        test "sentinel-value is off by default and honors levels and local ignores" {
            let code = "module A\nlet f name = defaultArg name \"\"\nlet g name = defaultArg name \"\""
            Check.isEmpty (Core.analyzeFiles [ "A.fs", code ] Core.defaultOptions |> findings "sentinel-value") "default"
            let report = Core.analyzeFiles [ "A.fs", code.Replace("let f", "// dotnet-metrics:ignore sentinel-value\nlet f") ] sentinelOptions
            Check.equal (report.Lints |> List.map (fun l -> l.Rule.Key, l.Line, l.Level)) [ "sentinel-value", 4, LintLevel.Warning ] "visible fallback"
        }
        test "positional-boolean points to each literal in calls and constructors" {
            Check.equal (positional "A.cs" "class A { void F() {\nSave((true), false);\nvar x = new B(false); } }")
                [ 2, 7; 2, 14; 3, 15 ] "C#"
            Check.equal (positional "A.vb" "Class A\nSub F()\nSave((True), False)\nDim x As New B(False)\nEnd Sub\nEnd Class")
                [ 3, 7; 3, 14; 4, 16 ] "VB"
            Check.equal (positional "A.fs" "module A\nlet a = save (true) false\nlet b = B.Save(true, false)\nlet c = new B(false)")
                [ 2, 15; 2, 21; 3, 16; 3, 22; 4, 15 ] "F#"
        }
        test "positional-boolean sees through nested F# tuple parentheses" {
            let code = "module A\nlet a = save ((true, false))\nlet b = save ((((true), (false))))\nlet t = ((true, false))\nlet f pair = pair = ((true, false))"
            Check.equal (positional "A.fs" code)
                [ 2, 16; 2, 22; 3, 18; 3, 26 ] "F#"
        }
        test "positional-boolean leaves named arguments, comparisons and tuple data alone" {
            Check.isEmpty (positional "A.cs" "class A { void F(bool b) { Save(b == true, force: false); var t = (true, b); } }") "C#"
            Check.isEmpty (positional "A.vb" "Class A\nSub F(b As Boolean)\nSave(b = True, force:=False)\nDim t = (True, b)\nEnd Sub\nEnd Class") "VB"
            Check.isEmpty (positional "A.fs" "module A\nlet f b = B.Save((b = true), force = false)\nlet t = true, false") "F#"
        }
        test "interchangeable-parameters reports each run once at its first parameter" {
            Check.equal (interchangeable "A.cs" "class A { A(\nint a, int b, int c, int d,\nstring x, string y, string z) {} }")
                [ 2, 1; 3, 1 ] "C#"
            Check.equal (interchangeable "A.vb" "Class A\nSub F(a As Integer, b As INTEGER, c As Integer, d As Integer)\nEnd Sub\nEnd Class")
                [ 2, 7 ] "VB"
            Check.equal (interchangeable "A.fs" "module A\nlet f (a:int) (b:int32) (c:int) (d:int) = ()\ntype B(x:string, y:string, z:string) = class end\nlet g = fun (a:int, b:int, c:int) -> ()")
                [ 2, 8; 3, 8; 4, 14 ] "F#"
        }
        test "interchangeable-parameters stops at different, unknown and domain types" {
            Check.isEmpty (interchangeable "A.cs" "class A { void F(int a, int b, bool c, int d, A x, A y, A z) {} }") "C#"
            Check.isEmpty (interchangeable "A.vb" "Class A\nSub F(a As Integer, b As Integer, c As Boolean, d As Integer, x As A, y As A, z As A)\nEnd Sub\nEnd Class") "VB"
            Check.isEmpty (interchangeable "A.fs" "module A\nlet f (a:int) (b:int) c (d:int) (x:Id) (y:Id) (z:Id) = ()") "F#"
        }
    ]

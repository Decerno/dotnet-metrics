/// Syntax trees tens of thousands of levels deep: generated tables, long
/// blocks and chains. Each overflowed the stack and killed the run.
module DotnetMetrics.Tests.DeepTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private n = 30000

let private lines (f: int -> string) = [ for i in 0 .. n - 1 -> f i ] |> String.concat "\n"

[<Tests>]
let tests =
    testList "deep trees" [
        test "an F# array literal of tens of thousands of items is analyzed" {
            let source = "module M\nlet table = [| " + ([ for i in 0 .. n - 1 -> $"{i}us" ] |> String.concat ";") + " |]\n"
            let r = Core.analyzeFiles [ "M.fs", source ] Core.defaultOptions
            Check.isEmpty r.Errors "files not analyzed"
            Check.equal (r.Files |> List.map _.Path) [ "M.fs" ] "analyzed"
        }
        test "an F# block of tens of thousands of statements is walked to its end" {
            let source = "module M\nlet run x =\n" + lines (fun i -> $"    if x = {i} then printfn \"{i}\"") + "\n"
            let f = fsharp source |> unitNamed "run"
            Check.equal f.Cyclomatic (n + 1) "one per if"
            Check.equal f.Cognitive n "one per if"
            Check.equal f.Lloc (2 * n) "the binding, each if and each sequence step"
        }
        test "an F# pipeline and condition tens of thousands long are walked to their ends" {
            let pipe = [ for _ in 1 .. n -> " |> f" ] |> String.concat ""
            let condition = [ for i in 1 .. n -> $"x > {i}" ] |> String.concat " && "
            let source = $"module M\nlet f x = x\nlet run () =\n    0{pipe}\nlet ok x = if {condition} then 1 else 0\n"
            let file = fsharp source
            Check.equal (unitNamed "run" file).Cyclomatic 1 "a pipeline decides nothing"
            Check.equal (unitNamed "ok" file).Cyclomatic (n + 1) "the if and each &&"
            Check.equal (unitNamed "ok" file).Cognitive 2 "the if and one run of &&"
            Check.contains (ruleNames file) "complex-condition" "the condition's operators counted"
        }
        test "an F# let thousands deep in the value of another makes its term in linear time" {
            let nested = [ 0 .. n / 5 - 1 ] |> List.fold (fun inner i -> $"(let a{i} = {inner} in a{i} + 1)") "0"
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = fsharp $"module M\nlet run () =\n    let r = {nested}\n    r\n" |> unitNamed "run"
            Check.isLessThan clock.Elapsed.TotalSeconds 15.0 "reading each let's locals anew took 31 s"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "an F# or-pattern of tens of thousands of cases is read in linear time" {
            let cases = [ for i in 0 .. n - 1 -> $"K{i}" ] |> String.concat " | "
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = fsharp $"module M\nlet run x =\n    let k = match x with {cases} -> 1 | _ -> 2\n    k\n" |> unitNamed "run"
            Check.isLessThan clock.Elapsed.TotalSeconds 10.0 "a list per level took 20 s"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "an F# pattern given a type thousands of times over is read in linear time" {
            let depth = 3000
            let nested = String.replicate depth "(" + "x" + String.replicate depth " : int)"
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = fsharp $"module M\nlet run {nested} = x\n" |> unitNamed "run"
            Check.isLessThan clock.Elapsed.TotalSeconds 5.0 "looking for names below each type anew took 13 s"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "thousands of local functions on one F# line are read in linear time" {
            let count = 1500
            let items = [ for i in 1 .. count -> $"(let f{i} y = y + 1 in f{i} x)" ] |> String.concat "; "
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = fsharp $"module M\nlet run x = [ {items} ]\n" |> unitNamed "run"
            Check.isLessThan clock.Elapsed.TotalSeconds 12.0 "reading the line anew for each took 29 s"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "an F# pattern nested hundreds deep tells of each name it holds once" {
            let depth = 400
            let nested = String.replicate depth "Node (" + "n" + String.replicate depth ")"
            let f = fsharp $"module M\nlet run x =\n    match x with\n    | {nested} -> n\n    | _ -> 0\n" |> unitNamed "run"
            Check.isLessThan f.Term.Value.Touches.Length (4 * depth) "telling of all below at each level took 80,204"
        }
        test "nested Lazy patterns record a linear number of touches even when forcing is possible" {
            let depth = 400
            let nested = String.replicate depth "Lazy (" + "n" + String.replicate depth ")"
            let f = fsharp $"module M\nlet run x =\n    let z = lazy 0\n    match x with\n    | {nested} -> n\n    | _ -> z.Value\n" |> unitNamed "run"
            Check.isLessThan f.Term.Value.Touches.Length (8 * depth) "nested forces"
        }
        test "an Expecto list of thousands of tests is read to its end" {
            let count = n / 10
            let items = [ for i in 0 .. count - 1 -> $"        test \"t{i}\" {{ Expect.equal {i} {i} \"same\" }}" ] |> String.concat "\n"
            let source = "module M\nopen Expecto\n[<Tests>]\nlet tests =\n    testList \"all\" [\n" + items + "\n    ]\n"
            let r = Core.analyzeFiles [ "M.fs", source ] Core.defaultOptions
            Check.equal r.Tests.Cases.Length count "one per item"
        }
        test "a C# chain of tens of thousands of operators is walked to its end" {
            let condition = [ for i in 1 .. n -> $"x > {i}" ] |> String.concat " || "
            let f = csharp $"class C {{ bool F(int x) {{ return {condition}; }} }}" |> unitNamed "F"
            Check.equal f.Cyclomatic n "one plus each ||"
            Check.equal f.Cognitive 1 "one run of ||"
        }
        test "a C# chain of thousands of unbraced ifs, each declaring an out variable, makes its term in linear time" {
            let chain = [ for i in 0 .. n / 10 - 1 -> $"if (int.TryParse(s, out var v{i}))\n" ] |> String.concat ""
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = csharp $"class C {{ void F(string s) {{\n{chain}Use(v0);\n}} }}" |> unitNamed "F"
            Check.isLessThan clock.Elapsed.TotalSeconds 10.0 "reading each if's locals anew took 37 s"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "a VB chain of tens of thousands of operators is walked to its end" {
            let condition = [ for i in 1 .. n -> $"x > {i}" ] |> String.concat " OrElse "
            let source = $"Class C\n    Function F(x As Integer) As Boolean\n        Return {condition}\n    End Function\nEnd Class\n"
            let f = Core.analyzeSource "Sample.vb" source |> unitNamed "F"
            Check.equal f.Cyclomatic n "one plus each OrElse"
            Check.equal f.Cognitive 1 "one run of OrElse"
        }
        test "a VB chain of tens of thousands of Nots makes its term in linear time" {
            let chain = String.replicate n "Not " + "True"
            let source = $"Class C\n    Function F() As Boolean\n        Return {chain}\n    End Function\nEnd Class\n"
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let f = Core.analyzeSource "Sample.vb" source |> unitNamed "F"
            Check.isLessThan clock.Elapsed.TotalSeconds 10.0 "asking each Not whether its operand is a Boolean anew"
            Check.isTrue f.Term.IsSome "a term"
        }
        test "a tree too deep even for the large stack fails its file, not the process" {
            let rec down depth =
                LargeStack.guard ()
                if depth = 0 then 0 else 1 + down (depth - 1)
            let message = try LargeStack.runWith (4 * 1024 * 1024) (fun () -> down System.Int32.MaxValue) |> string with e -> e.Message
            Check.stringStarts message "nested too deeply to analyze" ""
        }
    ]

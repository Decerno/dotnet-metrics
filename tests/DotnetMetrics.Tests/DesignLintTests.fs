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

[<Tests>]
let tests =
    testList "design lints" [
        test "positional-boolean points to each literal in calls and constructors" {
            Check.equal (positional "A.cs" "class A { void F() {\nSave((true), false);\nvar x = new B(false); } }")
                [ 2, 7; 2, 14; 3, 15 ] "C#"
            Check.equal (positional "A.vb" "Class A\nSub F()\nSave((True), False)\nDim x As New B(False)\nEnd Sub\nEnd Class")
                [ 3, 7; 3, 14; 4, 16 ] "VB"
            Check.equal (positional "A.fs" "module A\nlet a = save (true) false\nlet b = B.Save(true, false)\nlet c = new B(false)")
                [ 2, 15; 2, 21; 3, 16; 3, 22; 4, 15 ] "F#"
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

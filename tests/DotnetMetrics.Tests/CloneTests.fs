module DotnetMetrics.Tests.CloneTests

open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

/// Each body line and its tokens, a local as $ and its name.
let private linesOf (tokens: BodyToken array) =
    tokens
    |> List.ofArray
    |> List.groupBy _.Line
    |> List.map (fun (line, ts) -> line, ts |> List.map (fun t -> if t.Window = WindowKind.Local then "$" + t.Text else t.Text) |> String.concat " ")

let private bodyOf path name source =
    (Core.analyzeSource path source).Functions |> List.find (fun f -> f.SimpleName = name) |> _.BodyTokens |> linesOf

let private range a b = { FromLine = a; ToLine = b }

let private place path line endLine = { Path = path; Name = $"{path}:{line}"; Span = fixtureSpan { FromLine = line; ToLine = endLine } 2 }

/// A token standing for a line of code that names something.
let private token line text = { Line = line; Text = text; Window = WindowKind.Content; Role = BodyRole.Other }

/// A unit whose body lines are texts, one a line from firstLine on, each line
/// one token, so that a window of 4 is four lines.
let private unitOf language path line (texts: string list) : Clones.Unit =
    { Place = place path line (line + texts.Length + 1)
      Language = language
      Tokens = texts |> List.mapi (fun i text -> token (line + 1 + i) text) |> Array.ofList }

let private csUnitAt path line texts = unitOf SourceLanguage.CSharp path line texts

/// A C# unit at line 1 of path.
let private csUnit path texts = unitOf SourceLanguage.CSharp path 1 texts

let private detectAt minEntropy minDensity minShared units =
    Clones.detectWith { Window = 4; MinDensity = minDensity; MinSharedWindows = (fun _ -> minShared); MinEntropy = minEntropy } units

let private detect minDensity minShared units = detectAt Clones.minEntropy minDensity minShared units

let private shared = [ for i in 1 .. 6 -> $"copied{i} ( arg{i} ) ;" ]
/// Closing brackets ending nested calls, as in an object mapper: 2 bits.
let private closers = List.replicate 2 [ "} ) ;"; "} ;"; ") ;"; "}" ] |> List.concat

let private uniqueTail = [ for i in 1 .. 6 -> $"own {i}" ]

/// Six statements, its locals and the table named by the caller, so a match
/// comes from normalization rather than identical text.
let private csClass cls (table: string) =
    $$"""class {{cls}} {
  void Load() {
    var {{table}}Conn = OpenConnection(server); // open it
    var cmd = {{table}}Conn.CreateCommand();
    cmd.CommandText = "SELECT * FROM {{table}}";
    var reader = cmd.ExecuteReader();
    while (reader.Read() && count < 10) {
      results.Add(MapRow(reader));
    }
  }
}
"""

let private vbClass cls (table: string) =
    $"""Class {cls}
    Sub Load()
        Dim {table}Conn = OpenConnection(server) ' open it
        Dim cmd = {table}Conn.CreateCommand()
        cmd.CommandText = "SELECT * FROM {table}"
        Dim reader = cmd.ExecuteReader()
        While reader.Read() And count < 10
          results.Add(MapRow(reader))
        End While
    End Sub
End Class
"""

let private fsModule name (table: string) =
    $"""module {name}

let load server =
    let conn{table} = openConnection server // open it
    let cmd = conn{table}.CreateCommand ()
    cmd.CommandText <- "SELECT * FROM {table}"
    let reader = cmd.ExecuteReader ()
    while reader.Read () && count < 10 do
        results.Add (mapRow reader)
"""

/// The examples of issue #8: a call, then structure that recurs with any call.
let private csStructure cls (call: string) =
    $$"""class {{cls}} {
  int A(int x) {
    if ({{call}}(x))
    {
      {{call}}Done();
    }
    else
    {
      return x;
    }
    return 1;
  }
  bool C(int[] xs) {
    foreach (var x in xs)
    {
      if ({{call}}Found(x))
      {
        return true;
      }
    }
    return false;
  }
}
"""

let private vbStructure cls (call: string) =
    $"""Class {cls}
    Function A(x As Integer) As Boolean
        If {call}(x) Then
            {call}Done()
        Else
            Return True
        End If
        Return False
    End Function
End Class
"""

let private fsStructure name (call: string) =
    $"""module {name}

let a x =
    match {call} x with
    | Some y -> y
    | None -> 0
"""

let private analyze files = Core.analyzeFiles files Core.defaultOptions

[<Tests>]
let tests =
    testList "clones" [
        testList "body lines" [
            test "C# leaves out the signature, braces and comments, and marks locals" {
                let body = bodyOf "A.cs" "Load" (csClass "A" "Customers")
                Check.equal (List.map fst body) [ 3 .. 9 ] "lines 3 to 9 hold the body"
                Check.equal (snd body.Head) "var $CustomersConn = OpenConnection ( server ) ;" "first line"
                Check.equal (snd body[2]) "$cmd . CommandText = \"\" ;" "locals marked, strings blanked"
            }
            test "VB leaves out the Sub and End Sub lines" {
                let body = bodyOf "A.vb" "Load" (vbClass "A" "Customers")
                Check.equal (List.map fst body) [ 3 .. 9 ] ""
                Check.isFalse (body |> List.exists (fun (_, text) -> text.Contains "Sub")) "no Sub"
            }
            test "F# leaves out the let line" {
                let body = bodyOf "A.fs" "load" (fsModule "A" "Customers")
                Check.equal (List.map fst body) [ 4 .. 9 ] ""
                Check.equal (snd body.Head) "let $connCustomers = openConnection $server" "a parameter is a local"
            }
            test "an F# return type stays out of the body" {
                let body = bodyOf "A.fs" "f" "module A\n\nlet f (x: int) : int =\n    let y = x + 1\n    y * 2\n"
                Check.equal body [ 4, "let $y = $x + 1"; 5, "$y * 2" ] ""
            }
            test "each F# string is one placeholder, however its pieces fall" {
                let source =
                    "module A\n\nlet f () =\n    let xs =\n        [ \"one two\"\n          \"three\\n\"\n          \"four\" ]\n"
                    + "    let s = \"\"\"long\n  text\n\"\"\"\n    let t = $\"a {xs} b\"\n    xs, s, t\n"
                Check.equal (bodyOf "A.fs" "f" source)
                    [ 4, "let $xs ="; 5, "[ \"\""; 6, "\"\""; 7, "\"\" ]"; 8, "let $s = \"\""; 11, "let $t = \"\" $xs \"\""; 12, "$xs , $s , $t" ] ""
            }
            test "C# arrow bodies and accessors are bodies too" {
                let source = "class A {\n  int P {\n    get {\n      return 1;\n    }\n  }\n  int M() =>\n    2;\n}\n"
                Check.equal (bodyOf "A.cs" "P" source) [ 4, "1" ] "an accessor of one return reads as its arrow"
                Check.equal (bodyOf "A.cs" "M" source) [ 8, "2" ] "arrow"
            }
        ]
        testList "windows" [
            let tokens (spec: (int * string) list) =
                spec |> List.map (fun (line, text) -> { Line = line; Text = text.TrimStart '$'; Window = (if text.StartsWith "$" then WindowKind.Local else WindowKind.Content); Role = BodyRole.Other }) |> Array.ofList
            test "every run of window tokens is a window, over the lines it spans" {
                let ts = tokens [ 3, "a"; 5, "b"; 5, "c"; 7, "d"; 9, "e" ]
                Check.equal (Clones.keys 4 ts).Length 2 ""
                Check.equal ([ 0; 1 ] |> List.map (Clones.windowLines 4 ts)) [ range 3 7; range 5 9 ] ""
            }
            test "fewer tokens than the window make no window" { Check.isEmpty (Clones.keys 4 (tokens [ 1, "a"; 2, "b"; 3, "c" ])) "" }
            test "locals are numbered within each window, so only corresponding ones match" {
                let keys spec = Clones.keys 4 (tokens spec)
                let ab = keys [ 1, "$a"; 1, "="; 1, "$b"; 1, ";" ]
                Check.equal (keys [ 1, "$x"; 1, "="; 1, "$y"; 1, ";" ]) ab "renamed alike"
                Check.isFalse (keys [ 1, "$x"; 1, "="; 1, "$x"; 1, ";" ] = ab) "one local where there were two"
                let shifted = keys [ 1, "$c"; 1, "$a"; 1, "="; 1, "$b"; 1, ";" ]
                Check.equal shifted[1] ab[0] "a local first seen in the window is $0 there"
                Check.isFalse (keys [ 1, "a"; 1, "="; 1, "b"; 1, ";" ] = ab) "a local is not a name kept as written"
            }
            test "merging joins overlapping and adjacent ranges" {
                Check.equal (Clones.mergeRanges [ range 10 12; range 1 4; range 3 6; range 7 8 ]) [ range 1 8; range 10 12 ] ""
                Check.equal (Clones.mergeRanges []) [] ""
            }
        ]
        testList "structure" [
            test "a window of structure where it occurs counts there for nothing, even when it carries elsewhere" {
                let tok window text = { Line = 2; Text = text; Window = window; Role = BodyRole.Other }
                let local = tok WindowKind.Local
                let structure = tok WindowKind.Structure
                let unit path tokens : Clones.Unit = { Place = place path 1 10; Language = SourceLanguage.CSharp; Tokens = tokens }
                let call path = unit path [| structure "return"; local "f"; structure "("; local "a"; structure ","; local "b"; structure ")"; structure ";" |]
                let tuple = unit "c.cs" [| structure "return"; structure "("; local "a"; structure ","; local "b"; structure ")"; structure ";" |]
                let found = detectAt 0.0 0.0 1 [ call "a.cs"; call "b.cs"; tuple ]
                Check.isFalse (found |> List.exists (fun c -> c.Place.Path = "c.cs")) "the tuple's windows are all structure"
                let a = found |> List.find (fun c -> c.Place.Path = "a.cs")
                Check.equal (a.Partners |> List.map _.Place.Path) [ "b.cs" ] "nor is it anyone's partner"
            }
            let named path name source =
                (Core.analyzeSource path source).Functions
                |> List.find (fun f -> f.SimpleName = name)
                |> _.BodyTokens
                |> Array.filter (fun t -> t.Window = WindowKind.Content)
                |> Array.map _.Text
                |> List.ofArray
            test "each language marks what says nothing copied alone" {
                Check.equal (named "A.cs" "A" (csStructure "A" "Alpha")) [ "Alpha"; "AlphaDone" ] "C# braces, else, return $0 ;"
                Check.equal (named "A.cs" "C" (csStructure "A" "Alpha")) [ "AlphaFound" ] "C# var, return true/false ;"
                Check.equal (named "A.vb" "A" (vbStructure "A" "Alpha")) [ "alpha"; "alphadone" ] "VB Else, End If, Return True"
                Check.equal (named "A.fs" "a" (fsStructure "A" "alpha")) [ "alpha" ] "F# |, ->, Some, None"
                let csGuard = "class A {\n  bool G(object x) {\n    if (x is null) { return false; }\n    return x is bool;\n  }\n}\n"
                Check.equal (named "A.cs" "G" csGuard) [ "is"; "is" ] "C# keywords that are operators count"
                let vbGuard =
                    "Class A\n  Function G(x As Object) As Boolean\n    If x IsNot Nothing AndAlso TypeOf x Is Boolean Then\n      Return CType(x, Boolean)\n    End If\n    Return False\n  End Function\nEnd Class\n"
                Check.equal (named "A.vb" "G" vbGuard) [ "isnot"; "andalso"; "typeof"; "is"; "ctype" ] "and VB's"
            }
            test "a window carries more than structure with a name, an operator, or a call or index of a local" {
                let carry spec =
                    spec
                    |> List.map (fun (text: string) ->
                        { Line = 1; Text = text.TrimStart('$').TrimEnd '!'; Window = (if text.StartsWith "$" then WindowKind.Local elif text.EndsWith "!" then WindowKind.Structure else WindowKind.Content); Role = BodyRole.Other })
                    |> Array.ofList
                    |> Clones.carriers 3
                    |> List.ofArray
                Check.equal (carry [ "}!"; "else!"; "{!"; "return!"; "$x"; ";!" ]) [ false; false; false; false ] "structure"
                Check.equal (carry [ "$x"; "+"; "$y"; ";!"; "}!" ]) [ true; true; false ] "an operator"
                Check.equal (carry [ "$f"; "(!"; ")!"; ";!"; "}!" ]) [ true; true; false ] "a call of a local"
                Check.equal (carry [ "$a"; "[!"; "0!"; "]!"; ";!" ]) [ true; true; false ] "an index of one"
            }
            test "windows of structure alone pair nothing, though shared" {
                let options =
                    let clones = Map [ "window-tokens", 4.0; "min-shared-windows", 1.0; "min-entropy", 0.0; "min-density", 0.0 ]
                    { Core.defaultOptions with Thresholds = Map [ "clones", clones ] }
                for (a, b) in [ ("A.cs", csStructure "A" "Alpha"), ("B.cs", csStructure "B" "Beta")
                                ("A.vb", vbStructure "A" "Alpha"), ("B.vb", vbStructure "B" "Beta")
                                ("A.fs", fsStructure "A" "alpha"), ("B.fs", fsStructure "B" "beta") ] do
                    let bodies = [ a; b ] |> List.map (fun f -> (Core.analyzeSource (fst f) (snd f)).Functions |> List.map _.BodyTokens)
                    let keys = bodies |> List.map (List.collect (Clones.keys 4 >> List.ofArray) >> Set.ofList)
                    Check.isNonEmpty (Set.intersect keys[0] keys[1]) $"{fst a} shares windows"
                    Check.isEmpty (Core.analyzeFiles [ a; b ] options).Clones (fst a)
            }
            test "dotnet/efcore's forwarded parameter lists and dotnet/fsharp's tuple patterns pair nothing at the defaults" {
                let ps = [ for i in 1 .. 15 -> $"p{i}" ]
                let forward cls call =
                    $"""class {cls} {{
  object M(object c, {ps |> List.map (sprintf "int %s") |> String.concat ", "}) {{
    return {call}(c, {String.concat ", " ps});
  }}
}}
"""
                let unpack name case call =
                    $"""module {name}

let f x =
    let ({case}({String.concat ", " ps})) = x
    {call} p1 p15
"""
                for case, files in [ "forwarded", [ "A.cs", forward "A" "ExecuteCore"; "B.cs", forward "B" "LogFoundColumn" ]
                                     "unpacked", [ "A.fs", unpack "A" "ValScheme" "publish"; "B.fs", unpack "B" "Args" "compile" ] ] do
                    let counts = files |> List.map (fun (path, source) -> (Core.analyzeSource path source).Functions.Head.BodyTokens |> Clones.keys Clones.window |> Array.countBy id |> Map.ofArray)
                    let shared = counts[0] |> Map.toList |> List.sumBy (fun (k, n) -> min n (counts[1] |> Map.tryFind k |> Option.defaultValue 0))
                    Check.isTrue (shared >= Clones.minSharedWindows) $"{case} shares enough windows to pair on before"
                    Check.isEmpty (analyze files).Clones case
            }
        ]
        testList "parameterized bodies" [
            let short files = Core.analyzeFiles files { Core.defaultOptions with Thresholds = limit "parameterized-bodies" "min-tokens" 1.0 }
            /// The calls and types of the one group two bodies make, if they make one.
            let slots path source =
                (short [ path, source ]).ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
            test "an F# function given its argument by a pipe is called" {
                for pipe in [ (fun f -> $"a + 2 |> {f}"); (fun f -> $"{f} <| a + 2"); (fun f -> $"(a, 2) ||> {f}") ] do
                    let save, load = pipe "save", pipe "load"
                    let source = $"module M\nlet one (a: int) =\n    let b = {save}\n    b * 3\nlet two (a: int) =\n    let b = {load}\n    b * 3\n"
                    Check.equal (slots "M.fs" source) [ [ [ "save" ], []; [ "load" ], [] ] ] source
            }
            test "an F# function is called though a local elsewhere has its name" {
                let source = "module M\nlet other (save: int) (load: int) = save - load\nlet one (a: int) =\n    let b = save (a + 2)\n    b * 3\nlet two (a: int) =\n    let b = load (a + 2)\n    b * 3\n"
                Check.equal (slots "M.fs" source) [ [ [ "save" ], []; [ "load" ], [] ] ] ""
            }
            test "F# operators and builders are not calls" {
                for a, b in [ "log (-a) * 3", "log (~~~a) * 3"; "async { return log a }", "task { return log a }" ] do
                    Check.isEmpty (slots "M.fs" $"module M\nlet one (a: int) = {a}\nlet two (a: int) = {b}\n") a
            }
            test "F# nullable and anonymous record annotations name types" {
                for annotated in [ (fun t -> $"{t} | null"); (fun t -> $"{{| P: {t} |}}") ] do
                    let stone, leaf = annotated "Stone", annotated "Leaf"
                    let source = $"module M\nlet one (a: int) =\n    let b: {stone} = make a\n    log b * 3\nlet two (a: int) =\n    let b: {leaf} = make a\n    log b * 3\n"
                    Check.equal (slots "M.fs" source |> List.map (List.map snd)) [ [ [ "Stone" ]; [ "Leaf" ] ] ] source
            }
            test "a C# pattern or case naming a type the file declares names a type" {
                let types = "class Stone {} class Leaf {} "
                for body in
                    [ (fun t -> $"if (o is not {t}) return Log(o) * 3; return 1;"); (fun t -> $"switch (o) {{ case {t}: return Log(o) * 3; }} return 1;"); (fun t -> $"return o switch {{ {t} => Log(o) * 3, _ => 1 }};") ] do
                    let stone, leaf = body "Stone", body "Leaf"
                    let source = $"class Box {{ int A(object o) {{ {stone} }} int B(object o) {{ {leaf} }} }}"
                    Check.equal (slots "Box.cs" (types + source) |> List.map (List.map snd)) [ [ [ "Stone" ]; [ "Leaf" ] ] ] source
                    Check.isEmpty (slots "Box.cs" source) "without the types, a constant"
            }
            test "a nested type is reached through its type, not a property of that name" {
                let cs = "class Color { public class Shade { public static int Mix(int n) => n; } }\nclass Tint { public class Shade { public static int Mix(int n) => n; } }\nclass Box { Color Color; Tint Tint; int A(int n) => Color.Shade.Mix(n + 1) * 2; int B(int n) => Tint.Shade.Mix(n + 1) * 2; }"
                let renamed files = (short files).RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed)
                Check.isEmpty (renamed [ "Box.cs", cs ]) "C#"
                let shade name = $"Class {name}\nPublic Class Shade\nPublic Shared Function Mix(n As Integer) As Integer\nReturn n\nEnd Function\nEnd Class\nEnd Class\n"
                let mix name color = $"Function {name}(n As Integer) As Integer\nReturn {color}.Shade.Mix(n + 1) * 2\nEnd Function\n"
                let vb = shade "Color" + shade "Tint" + "Class Box\nProperty Color As Color\nProperty Tint As Tint\n" + mix "A" "Color" + mix "B" "Tint" + "End Class\n"
                Check.isEmpty (renamed [ "Box.vb", vb ]) "VB"
            }
            test "a VB local hides a module of its name" {
                let body name tool call = $"Function {name}({tool} As Tool, n As Integer) As Integer\nReturn {tool}.{call}(n + 1) * 2\nEnd Function\n"
                let source = "Module Bed\nSub Plant()\nEnd Sub\nEnd Module\nClass Work\n" + body "A" "bed" "Plant" + body "B" "hoe" "Prune" + body "C" "rake" "Plant" + "End Class\n"
                Check.equal (slots "Work.vb" source |> List.map (List.map fst)) [ [ [ "Plant" ]; [ "Prune" ]; [ "Plant" ] ] ] ""
            }
            test "VB reports a type as it is written, not a local of its name" {
                let body name local t = $"Function {name}(n As Integer) As Integer\nDim {local} = New {t}(n)\nReturn {local}.Weight * 2\nEnd Function\n"
                Check.equal (slots "Work.vb" ("Class Work\n" + body "A" "stone" "Stone" + body "B" "leaf" "Leaf" + "End Class\n") |> List.map (List.map snd)) [ [ [ "Stone" ]; [ "Leaf" ] ] ] ""
            }
            test "the longest bodies come first, then those with most copies" {
                let methods prefix calls body = calls |> List.map (fun call -> $"int {prefix}{call}(int n) {{ {body call} }} ") |> String.concat ""
                let source =
                    "class Box { "
                    + methods "Short" [ "Dig"; "Sow"; "Hoe"; "Rake"; "Trim"; "Mow" ] (fun call -> $"return {call}(n + 1) * 2;")
                    + methods "Pair" [ "Lift"; "Drop" ] (fun call -> $"var a = {call}(n + 1); var b = a * n; return a - b + 3;")
                    + methods "Trio" [ "Push"; "Pull"; "Turn" ] (fun call -> $"var a = {call}(n - 1); var b = a * n; return a + b - 3;")
                    + "}"
                let groups = (short [ "Box.cs", source ]).ParameterizedBodies
                Check.equal (groups |> List.map _.Instances.Length) [ 3; 2; 6 ] ""
                Check.equal groups[0].TokenCount groups[1].TokenCount "equally long"
                let repeated = groups |> List.map (fun g -> (g.Instances.Length - 1) * g.TokenCount)
                Check.isTrue (repeated[2] > repeated[1]) "the short body repeats more tokens than the pair"
            }
            test "arbitrary call and type names vary independently with first-use slots" {
                let r = analyze [ "A.cs", """class A {
                    Pipe east, west;
                    object A1(int n) { var q = east.Blue<Stone>(new Stone(), n); return Wrap(q); }
                    object A2(int x) { var y = west.Turn<Sand>(new Sand(), x); return Wrap(y); }
                    object B(int n) { var q = west.Turn<Sand>(new Clay(), n); return Wrap(q); }
                    object C(int n) { var q = west.Turn<Sand>(new Sand(), n); return Turn(q); }
                }""" ]
                Check.isEmpty r.RepeatedBodies "existing comparisons keep invoked members concrete"
                let g = List.exactlyOne r.ParameterizedBodies
                Check.equal g.Varies (Varying.Calls ||| Varying.Types ||| Varying.Fields) "east and west vary too"
                Check.equal (g.Instances |> List.map (fun s -> s.Definition.Name, s.Calls, s.Types))
                    [ "A.A1", [ "Blue"; "Wrap" ], [ "Stone" ]; "A.A2", [ "Turn"; "Wrap" ], [ "Sand" ] ] ""
                Check.equal r.Summary.ParameterizedBodies 1 ""
                for report in [ Report.render r 10; Html.render r 10 ] do
                    Check.stringContains report "Blue, Turn" ""
                    Check.stringContains report "Stone, Sand" ""
                use doc = JsonDocument.Parse (Json.render r)
                let group = doc.RootElement.GetProperty("parameterized_bodies").[0]
                Check.equal [ for v in group.GetProperty("varies").EnumerateArray () -> v.GetString () ] [ "calls"; "types"; "fields" ] ""
                Check.equal (group.GetProperty("instances").[1].GetProperty("types").[0].GetString ()) "Sand" ""
            }
            test "static receivers, member reads and argument reuse stay concrete" {
                let r = analyze [ "A.cs", """class A {
                    Pipe x, y;
                    void A1(int a) { Console.WriteLine(a); }
                    void A2(int b) { Debug.Trace(b); }
                    int A3() => x.Blue.Value;
                    int A4() => y.Green.Value;
                    void A5(int a) { x.Call(a, a); }
                    void A6(int a, int b) { y.Run(a, b); }
                    void A7() { x.Step(); }
                    void A8() { y.Step(); }
                }""" ]
                Check.isEmpty r.ParameterizedBodies "field-only copies stay with repeated bodies"
                Check.equal (List.exactlyOne r.RepeatedBodies).Match FieldsRenamed ""
            }
            test "generic and cast types can vary without changing a call" {
                let r = short [ "A.cs", """class A {
                    object One(object a) { var s = (Stone)a; return Wrap<Stone>(s, s); }
                    object Two(object b) { var s = (Leaf)b; return Wrap<Leaf>(s, s); }
                    object Three(object b) { var s = (Sand)b; return Wrap<Leaf>(s, s); }
                }""" ]
                let group = List.exactlyOne r.ParameterizedBodies
                Check.equal (group.Varies, group.Instances.Length) (Varying.Types, 2) ""
            }
            test "the varying fields show beside the varying calls" {
                let r = analyze [ "A.cs", """class A {
                    Pipe east, west;
                    int One(int n) { var q = east.Blue(n, n + 1); return east.Count + q * 2; }
                    int Two(int n) { var q = west.Turn(n, n + 1); return west.Count + q * 2; }
                }""" ]
                let g = List.exactlyOne r.ParameterizedBodies
                Check.equal g.Varies (Varying.Calls ||| Varying.Fields) ""
                Check.equal (g.Instances |> List.map _.Fields) [ [ "east" ]; [ "west" ] ] ""
                for report in [ Report.render r 10; Html.render r 10 ] do
                    Check.stringContains report "@0 = Blue, Turn / #0 = east, west" ""
                use doc = JsonDocument.Parse (Json.render r)
                let group = doc.RootElement.GetProperty("parameterized_bodies").[0]
                Check.equal [ for v in group.GetProperty("varies").EnumerateArray () -> v.GetString () ] [ "calls"; "fields" ] ""
                Check.equal (group.GetProperty("instances").[1].GetProperty("fields").[0].GetString ()) "west" ""
            }
            test "a repeated call stays apart from two calls of different names" {
                let files = [ "A.cs", """class A {
                    void One(int a) { Up(a); Up(a); }
                    void Two(int b) { Down(b); Down(b); }
                    void Three(int c) { Up(c); Down(c); }
                }""" ]
                let g = List.exactlyOne (short files).ParameterizedBodies
                Check.equal (g.Varies, g.Instances.Length) (Varying.Calls, 2) ""
                let high = { Core.defaultOptions with Thresholds = limit "parameterized-bodies" "min-tokens" 11.0 }
                Check.isEmpty (Core.analyzeFiles files high).ParameterizedBodies ""
            }
            test "VB casing alone does not vary a call or type slot" {
                let source = """Class A
    Sub One(x As A)
        Spin(Of Plum)(x)
        Spin(Of Plum)(x)
    End Sub
    Sub Two(y As A)
        SPIN(Of PLUM)(y)
        SPIN(Of PLUM)(y)
    End Sub
End Class"""
                Check.isEmpty (short [ "A.vb", source ]).ParameterizedBodies ""
            }
            test "VB keeps lowercase first spellings and shows only varying slots" {
                let source = """Class A
    Sub One(x As A)
        spin(Of plum)(x)
        Spin(Of Plum)(x)
        Finish(x)
    End Sub
    Sub Two(y As A)
        SPIN(Of PLUM)(y)
        SPIN(Of PLUM)(y)
        StopNow(y)
    End Sub
End Class"""
                let g = List.exactlyOne (short [ "A.vb", source ]).ParameterizedBodies
                Check.equal g.Instances.Head.Calls [ "spin"; "Finish" ] ""
                Check.equal g.Instances.Head.Types [ "plum" ] ""
                Check.equal g.Varies Varying.Calls ""
                Check.equal (Report.variations g) "@1 = Finish, StopNow" ""
            }
            test "VB calls and types match whatever their case" {
                let source = """Class A
    Sub One(x As A)
        Spin(Of Plum)(x)
        SPIN(Of PLUM)(x)
    End Sub
    Sub Two(y As A)
        GoUp(Of Lime)(y)
        GoUp(Of Lime)(y)
    End Sub
End Class"""
                let g = List.exactlyOne (short [ "A.vb", source ]).ParameterizedBodies
                Check.equal g.Varies (Varying.Calls ||| Varying.Types) ""
                Check.equal (g.Instances |> List.map (fun i -> i.Calls, i.Types)) [ [ "Spin" ], [ "Plum" ]; [ "GoUp" ], [ "Lime" ] ] "as first spelled"
                Check.stringContains (Report.render (short [ "A.vb", source ]) 10) "@0 = Spin, GoUp" ""
            }
            test "F# applications and explicit type arguments" {
                let source = """module M
let first (x: A) = x.Sweep<Wood>() + 1
let second (y: B) = y.Bring<Stone>() + 1
"""
                let g = List.exactlyOne (short [ "A.fs", source ]).ParameterizedBodies
                Check.equal g.Varies (Varying.Calls ||| Varying.Types) ""
            }
            test "every type position is a type slot, in each language" {
                let cs = """class A {
                    Seed One(object o) { Acorn a = new Acorn(); var n = typeof(Acorn).Name; if (o is Acorn) a.Depth = n.Length; return a as Seed ?? default(Acorn); }
                    Seed Two(object o) { Bean a = new Bean(); var n = typeof(Bean).Name; if (o is Bean) a.Depth = n.Length; return a as Seed ?? default(Bean); }
                }"""
                let vb = """Class A
    Function One(o As Object) As Seed
        Dim a As Acorn = New Acorn()
        If TypeOf o Is Acorn Then a.Depth = GetType(Acorn).Name.Length
        Return CType(a, Seed)
    End Function
    Function Two(o As Object) As Seed
        Dim a As Bean = New Bean()
        If TypeOf o Is Bean Then a.Depth = GetType(Bean).Name.Length
        Return CType(a, Seed)
    End Function
End Class"""
                let fs = """module M
type Seed() =
    member val Depth = 0 with get, set
type Acorn() = inherit Seed()
type Bean() = inherit Seed()
let one (o: obj) =
    let a: Acorn = Acorn()
    match o with
    | :? Acorn -> a.Depth <- typeof<Acorn>.Name.Length
    | _ -> ()
    a :> Seed
let two (o: obj) =
    let a: Bean = Bean()
    match o with
    | :? Bean -> a.Depth <- typeof<Bean>.Name.Length
    | _ -> ()
    a :> Seed
"""
                for path, source in [ "A.cs", cs; "A.vb", vb; "A.fs", fs ] do
                    let g = List.exactlyOne (short [ path, source ]).ParameterizedBodies
                    Check.equal (g.Varies, g.Instances |> List.map _.Types) (Varying.Types, [ [ "Acorn"; "Seed" ]; [ "Bean"; "Seed" ] ]) path
            }
            test "var, primitive types and namespaces keep their spelling" {
                let roles path source name =
                    (Core.analyzeSource path source).Functions |> List.find (fun f -> f.SimpleName = name) |> _.BodyTokens
                    |> Array.filter (fun t -> t.Role = BodyRole.TypeName) |> Array.map _.Text |> List.ofArray
                Check.equal (roles "A.cs" "class A { void F() { var a = new System.Text.StringBuilder(); string s = null; } }" "F") [ "StringBuilder" ] ""
                Check.equal (roles "A.fs" "module M\nlet f () = let s: string = null in System.Text.StringBuilder(s)" "f") [] "an F# application of a type it does not declare is a call"
                Check.equal (roles "A.fs" "module M\nlet f () = let s: string = null in new System.Text.StringBuilder(s)" "f") [ "StringBuilder" ] ""
            }
            test "the receiver of a static member of a declared type is no field" {
                let roles path source name =
                    (Core.analyzeSource path source).Functions |> List.find (fun f -> f.SimpleName = name) |> _.BodyTokens
                    |> Array.filter (fun t -> t.Text = "Color" || t.Text = "color") |> Array.map _.Role |> List.ofArray
                let cs = """class Color { public static Color FromName(string n) => null; public Color Darken() => this; }
class Lamp {
    Color Color { get; set; }
    Color Paint(string s) { var c = Color.FromName(s); return c ?? Color; }
    Color Dim() => Color.Darken();
}"""
                Check.equal (roles "A.cs" cs "Paint") [ BodyRole.Other; BodyRole.Field ] "the type, then the property"
                Check.equal (roles "A.cs" cs "Dim") [ BodyRole.Field ] "an instance member reaches the property"
                let vb = """Public Class Color
    Public Shared Function FromName(n As String) As Color
        Return Nothing
    End Function
End Class
Public Class Lamp
    Property Color As Color
    Function Paint(s As String) As Color
        Dim c = Color.FromName(s)
        Return If(c, Color)
    End Function
End Class"""
                Check.equal (roles "A.vb" vb "Paint") [ BodyRole.Other; BodyRole.Field ] "the type, then the property"
            }
            test "compile-time operators are no calls" {
                let calls path source name =
                    (Core.analyzeSource path source).Functions |> List.find (fun f -> f.SimpleName = name) |> _.BodyTokens
                    |> Array.filter (fun t -> t.Role = BodyRole.Call) |> Array.map _.Text |> List.ofArray
                Check.equal (calls "A.cs" "class A { void F(int s) { Check(s, nameof(s)); } }" "F") [ "Check" ] ""
                Check.equal (calls "A.fs" "module M\nlet f s = check s (nameof s)" "f") [ "check" ] ""
            }
            test "indexing is no call" {
                let calls path source name =
                    (Core.analyzeSource path source).Functions |> List.find (fun f -> f.SimpleName = name) |> _.BodyTokens
                    |> Array.filter (fun t -> t.Role = BodyRole.Call) |> Array.map _.Text |> List.ofArray
                let vb = """Public Module Store
    Public Names() As String = {"a"}
End Module
Public Class Base
    Protected Tags() As String
    Public Property Items As String()
End Class
Public Class Shelf
    Inherits Base
    Function Pick(i As Integer) As String
        Dim xs() As String = {"b"}
        Return Names(0) & Tags(1) & Me.Items(2) & xs(i) & Find(i)
    End Function
    Function Find(i As Integer) As String
        Return ""
    End Function
End Class"""
                Check.equal (calls "A.vb" vb "Pick") [ "find" ] "a local, field or property is indexed"
                let member' = "Class A\n    Sub F(log As Logger)\n        Dim write = 1\n        log.Write(write)\n    End Sub\nEnd Class"
                Check.equal (calls "A.vb" member' "F") [ "write" ] "a member named like a local is still called"
                Check.equal (calls "A.fs" "module M\nlet f (xs: int list) = g xs[0] + h [ 0 ]" "f") [ "g"; "h" ] "xs[0] indexes, h [ 0 ] applies"
                Check.equal (calls "A.cs" "class A { int[] xs; int F() => xs[0] + G(0); }" "F") [ "G" ] "C# indexes with its own syntax"
            }
            test "copies inside a parameterized group are listed once" {
                let r = short [ "A.cs", """class A {
                    Pipe east, west;
                    int One(int n) { var q = Blue(n, n + 1); return q * 2; }
                    int Two(int n) { var q = Blue(n, n + 1); return q * 2; }
                    int Three(int n) { var q = Turn(n, n + 1); return q * 2; }
                    int Four(int n) { var q = east.Mix(n); return q * 2; }
                    int Five(int n) { var q = west.Mix(n); return q * 2; }
                }""" ]
                Check.equal (List.exactlyOne r.ParameterizedBodies).Instances.Length 3 ""
                Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions.Length)) [ FieldsRenamed, 2 ] "One and Two are in the parameterized group"
                Check.equal r.Summary.RepeatedBodies 0 ""
            }
            test "a call through the current instance reads as the bare call" {
                let cs = """class A {
                    int One(int a) { var q = this.Run(a); return this.Run(q + 1); }
                    int Two(int a) { var q = Walk(a); return Walk(q + 1); }
                }"""
                let vb = """Class A
    Function One(a As Integer) As Integer
        Dim q = Me.Run(a)
        Return Me.Run(q + 1)
    End Function
    Function Two(a As Integer) As Integer
        Dim q = Walk(a)
        Return Walk(q + 1)
    End Function
End Class"""
                for path, source in [ "A.cs", cs; "A.vb", vb ] do
                    let g = List.exactlyOne (short [ path, source ]).ParameterizedBodies
                    Check.equal (g.Instances |> List.map _.Calls) [ [ "Run" ]; [ "Walk" ] ] path
            }
            test "one-call forwarders stay out, however low the floor" {
                let cs = """class A {
                        Bed _bed; Hose _hose;
                        void Plant(Seed s) => _bed.Plant(s);
                        void Prune(Seed s) => _bed.Prune(s);
                        void Water(Seed s) { _hose.Spray(s); }
                        Seed Find(int id) { return _bed.Find(id, "x"); }
                        Seed Seek(int id) { return _bed.Seek(id, "y"); }
                    }"""
                let vb = """Class B
    Private _rack As Rack
    Sub Hang(t As Tool)
        _rack.Hang(t)
    End Sub
    Sub Drop(t As Tool)
        _rack.Drop(t)
    End Sub
End Class"""
                let fs = """module C
let wrapA (x: int) = Some x
let wrapB (x: int) = string x
let wrapC (x: int) = ignore x
"""
                let files = [ "A.cs", cs; "B.vb", vb; "C.fs", fs ]
                Check.isEmpty (analyze files).ParameterizedBodies "under the default floor"
                Check.isEmpty (short files).ParameterizedBodies "a forwarder needs the default floor"
            }
            test "a branch, loop, block or query around one call is no forwarder" {
                let count path source = (analyze [ path, source ]).ParameterizedBodies.Length
                let args = String.concat ", " (List.replicate 12 "x")
                let cs body = "class S { object Save(params int[] v) => null; object Load(params int[] v) => null;\n" + String.concat "\n" [ for call in [ "Save"; "Load" ] -> $"object {call}All(bool allow, int x, int[] xs) {{ {body call} }}" ] + "\n}"
                let vb body = "Class S\n" + String.concat "" [ for call in [ "Save"; "Load" ] -> $"Function {call}All(allow As Boolean, x As Integer, xs As Integer()) As Object\n{body call}\nEnd Function\n" ] + "End Class\n"
                let fs body = "module M\n" + String.concat "" [ for call in [ "save"; "load" ] -> $"let {call}All (allow: bool) (x: int) =\n    {body call}\n" ]
                for what, path, source in
                    [ "C# if", "A.cs", cs (fun f -> $"if (allow) return {f}({args}); return null;")
                      "C# while", "A.cs", cs (fun f -> $"while (allow) {f}({args}); return null;")
                      "C# foreach", "A.cs", cs (fun f -> $"foreach (var y in xs) {f}(y, {args}); return null;")
                      "C# using", "A.cs", cs (fun f -> $"using ({f}({args})) return null;")
                      "C# query", "A.cs", cs (fun f -> $"return from y in xs select {f}(y, {args});")
                      "C# is", "A.cs", cs (fun f -> $"return {f}({args}) is string;")
                      "VB If", "A.vb", vb (fun f -> $"If allow Then Return {f}({args})\nReturn Nothing")
                      "VB AndAlso", "A.vb", vb (fun f -> $"Return allow AndAlso {f}({args})")
                      "F# if", "A.fs", fs (fun f -> $"if allow then {f} ({args}) else x") ] do
                    Check.equal (count path source) 1 what
                for what, path, source in
                    [ "C#", "A.cs", cs (fun f -> $"return {f}({args});")
                      "C# type keywords, null and default", "A.cs", cs (fun f -> $"return (string){f}(null, default, true, {args});")
                      "VB", "A.vb", vb (fun f -> $"Return {f}({args})")
                      "F#", "A.fs", fs (fun f -> $"{f} ({args})") ] do
                    Check.equal (count path source) 0 what
            }
            test "a VB lambda around one call is no forwarder" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count body =
                    (analyze [ "A.vb", "Class S\n" + String.concat "" [ for call in [ "Save"; "Load" ] -> $"Function {call}All(x As Integer) As Object\n{body call}\nEnd Function\n" ] + "End Class\n" ]).ParameterizedBodies.Length
                Check.equal (count (fun f -> $"Return Function(y) {f}(y, {args})")) 1 "Function"
                Check.equal (count (fun f -> $"Return Sub(y) {f}(y, {args})")) 1 "Sub"
                Check.equal (count (fun f -> $"Return {f}(x, {args})")) 0 "no lambda"
                Check.equal (count (fun f -> $"{f}(x, {args})\nExit Function")) 0 "Exit Function"
            }
            test "a forwarder may read members named like operators" {
                let args = String.concat ", " (List.replicate 12 "x")
                let cs = "class S { object Save(params object[] v) => null; object Load(params object[] v) => null;\n" + String.concat "\n" [ for f in [ "Save"; "Load" ] -> $"object {f}All(Other s, int x) {{ return {f}(s.mod, s.not, s.like, {args}); }}" ] + "\n}"
                let vb = "Class S\n" + String.concat "" [ for f in [ "Save"; "Load" ] -> $"Function {f}All(s As Other, x As Integer) As Object\nReturn {f}(s.Is, s.Mod, {args})\nEnd Function\n" ] + "End Class\n"
                let fs = "module M\n" + String.concat "" [ for f in [ "save"; "load" ] -> $"let {f}All (s: Other) (x: int) =\n    {f} (s.is, s.like, {args})\n" ]
                for path, source in [ "A.cs", cs; "A.vb", vb; "A.fs", fs ] do Check.isEmpty (analyze [ path, source ]).ParameterizedBodies path
            }
            test "an F# member named like a type of the file is called, not constructed" {
                let fields typeName =
                    (analyze [ "A.fs", $"module M\ntype {typeName} = int -> int\ntype A (k: int -> int) =\n    member x.cont = k\n    member x.Go (a: int) = x.cont (a * a + 1)\ntype B (k: int -> int) =\n    member x.next = k\n    member x.Go (a: int) = x.next (a * a + 1)\n" ]).RepeatedBodies
                    |> List.map _.Match
                Check.equal (fields "other") [ FieldsRenamed ] "another name"
                Check.equal (fields "cont") [ FieldsRenamed ] "the field's name"
                let slots receiver =
                    let f name call = $"let {name} (s: Store) (x: int) (y: int) =\n    let z = {receiver}.{call} (x * y + 2)\n    let w = z * z + x - y\n    w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\ntype Save (n: int) = class end\ntype Load (n: int) = class end\n" + f "a" "Save" + f "b" "Load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                Check.equal (slots "s") [ [ [ "Save" ], []; [ "Load" ], [] ] ] "a value's member"
                Check.equal (slots "(find s)") [ [ [ "find"; "Save" ], []; [ "find"; "Load" ], [] ] ] "a result's member"
                Check.equal (slots "M") [ [ [], [ "Save" ]; [], [ "Load" ] ] ] "a module's type"
            }
            test "an F# parameter or field named like a type of the file is no type where it is called" {
                let matches source = (analyze [ "A.fs", source ]).RepeatedBodies |> List.map _.Match
                let parameters typeName =
                    let f name next = $"let {name} (s: S) ({next}: int -> int) (x: int) (y: int) =\n    let z = {next} (x * y + 42)\n    let w = z * z + x - y\n    w * 3 + z - 42\n"
                    matches ($"module M\ntype {typeName} = int -> int\n" + f "a" "cont" + f "b" "next")
                let fields typeName =
                    matches $"module M\ntype {typeName} = int -> int\ntype A (cont: int -> int) =\n    member _.Go (a: int) = cont (a * a + 44) - a\ntype B (next: int -> int) =\n    member _.Go (a: int) = next (a * a + 44) - a\n"
                for typeName in [ "other"; "cont" ] do
                    Check.equal (parameters typeName) [ Exact ] $"parameter, {typeName}"
                    Check.equal (fields typeName) [ FieldsRenamed ] $"field, {typeName}"
                let types =
                    (analyze [ "A.fs", "module M\ntype Save (n: int) = class end\ntype Load (n: int) = class end\n" + String.concat "" [ for t in [ "Save"; "Load" ] -> $"let a{t} (x: int) (y: int) =\n    let w = x * x + x - y\n    let v = w * 3 + x - 42\n    {t} (v * w + 2)\nlet b{t} ({t}: int) = {t} + 1\n" ] ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                Check.equal types [ [ [], [ "Save" ]; [], [ "Load" ] ] ] "a type constructed beside a parameter of its name elsewhere"
            }
            test "an F# index of a value in parentheses is no call" {
                let count index =
                    (analyze [ "A.fs", "module M\n" + String.concat "" [ for f in [ "Rows"; "Columns" ] -> $"let a{f} (h: Grid) (x: int) (y: int) =\n    let z = (h.{f}){index}\n    let w = z * z + x - y\n    w * 3 + z - 1\n" ] ]).ParameterizedBodies.Length
                Check.equal (count "[x * y + 9]") 0 "computed"
                Check.equal (count "[9]") 0 "constant"
                Check.equal (count " [x * y + 9]") 1 "a list passed on"
            }
            test "an F# pipe into one call is a forwarder" {
                let count body =
                    (analyze [ "A.fs", "module M\n" + String.concat "" [ for call in [ "save"; "load" ] -> $"let {call}All (x: int) (y: int) =\n    {body call}\n" ] ]).ParameterizedBodies.Length
                let args = String.concat ", " (List.replicate 12 "x")
                for pipe in [ "|>"; "||>"; "|||>" ] do Check.equal (count (fun f -> $"({args}) {pipe} {f}")) 0 pipe
                for pipe in [ "<|"; "<||"; "<|||" ] do Check.equal (count (fun f -> $"{f} {pipe} ({args})")) 0 pipe
                Check.equal (count (fun f -> $"({args}, x + y) |> {f}")) 1 "an operator in its arguments"
            }
            test "an F# function called in parentheses, with a type or without, is called" {
                let calls body =
                    (analyze [ "A.fs", "module M\n" + String.concat "" [ for call in [ "save"; "load" ] -> $"let {call}All (x: int) (y: int) =\n    let z = {body call}\n    let w = z * z + x - y\n    w * 3 + z - 1\n" ] ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                for what, body in
                    [ "applied", (fun f -> $"({f}) (x * y + 2)")
                      "twice", (fun f -> $"(({f})) (x * y + 2)")
                      "typed", (fun f -> $"({f}: int -> int) (x * y + 2)")
                      "piped", (fun f -> $"x * y + 2 |> ({f})")
                      "piped back", (fun f -> $"({f}) <| x * y + 2") ] do
                    Check.equal (calls body) [ [ [ "save" ]; [ "load" ] ] ] what
                Check.isEmpty (calls (fun f -> $"max ({f}) (x * y + 2)")) "an argument is not called"
            }
            test "a VB variable named [Me] is another object than Me" {
                let count (extra: string) (parameters: string) first second =
                    let f name receiver call = $"Function {name}({parameters}k As Integer) As Object\nDim t = {receiver}{call}(k * 2 + 1)\nDim u = t.Name & \"-\" & k\nReturn u & t.Name & (k - 1)\nEnd Function\n"
                    (analyze [ "A.vb", "Class S\n" + extra + f "A" first "Save" + f "B" second "Load" + "End Class\n" ]).ParameterizedBodies.Length
                for what, extra, parameters in [ "parameter", "", "[Me] As S, "; "field", "Private [Me] As S\n", "" ] do
                    Check.equal (count extra parameters "[Me]." "") 0 $"{what}, bare"
                    Check.equal (count extra parameters "[Me]." "Me.") 0 $"{what}, Me"
                    Check.equal (count extra parameters "[Me]." "[Me].") 1 $"{what}, both"
                    Check.equal (count extra parameters "Me." "") 1 $"{what}, neither"
            }
            test "a call whose result is compared is no forwarder, whatever compares it" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count path source = (analyze [ path, source ]).ParameterizedBodies.Length
                let cs body = "class S {\n" + String.concat "\n" [ for f in [ "Save"; "Load" ] -> $"object {f}All(int x) => {body f};" ] + "\n}"
                let vb body = "Class S\n" + String.concat "" [ for f in [ "Save"; "Load" ] -> $"Function {f}All(x As Integer) As Object\nReturn {body f}\nEnd Function\n" ] + "End Class\n"
                let fs body = "module M\n" + String.concat "" [ for f in [ "save"; "load" ] -> $"let {f}All (x: int) =\n    {body f}\n" ]
                for op in [ "<"; ">"; "<="; ">=" ] do
                    Check.equal (count "A.cs" (cs (fun f -> $"{f}({args}) {op} 0"))) 1 $"C# {op}"
                    Check.equal (count "A.cs" (cs (fun f -> $"{f}({args}) is {op} 0"))) 1 $"C# is {op}"
                    Check.equal (count "A.vb" (vb (fun f -> $"{f}({args}) {op} 0"))) 1 $"VB {op}"
                    Check.equal (count "A.fs" (fs (fun f -> $"{f} ({args}) {op} 0"))) 1 $"F# {op}"
                Check.equal (count "A.vb" (vb (fun f -> $"{f}({args}) = 0"))) 1 "VB ="
                Check.equal (count "A.cs" (cs (fun f -> $"{f}<int>({args})"))) 0 "C# type arguments"
                Check.equal (count "A.cs" (cs (fun f -> $"{f}<List<List<int>>>({args})"))) 0 "C# nested type arguments"
                Check.equal (count "A.fs" (fs (fun f -> $"{f}<int> ({args})"))) 0 "F# type arguments"
            }
            test "a C# pattern or case of one name is a type where the file declares a delegate of that name" {
                let types declarations =
                    let f name t = $"int {name}(object o, int n) {{ if (o is not {t}) return n * 2 + n * 3 + n * 4 + n * 5; return n * 6 + 1; }}"
                    (analyze [ "A.cs", declarations + "class Box { " + f "A" "Stone" + f "B" "Leaf" + " }" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Types)
                Check.equal (types "delegate void Stone(); delegate int Leaf(int n); ") [ [ [ "Stone" ]; [ "Leaf" ] ] ] "delegates"
                Check.isEmpty (types "") "constants, for all the file says"
            }
            test "a C# name written with @ is no keyword" {
                let slots first second =
                    let f name start = $"int {name}(object o, int n) {{ var v = {start}; return n * 2 + n * 3 + n * 4 + n * 5 + 1; }}"
                    (analyze [ "A.cs", "class Box { " + f "A" first + f "B" second + " }" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                Check.equal (slots "(@dynamic)o" "(Leaf)o") [ [ [], [ "dynamic" ]; [], [ "Leaf" ] ] ] "a type"
                Check.isEmpty (slots "(dynamic)o" "(Leaf)o") "dynamic"
                Check.equal (slots "@nameof(o)" "Load(o)") [ [ [ "nameof" ], []; [ "Load" ], [] ] ] "a method"
                Check.isEmpty (slots "nameof(o)" "Load(o)") "nameof"
            }
            test "an F# type is constructed where its path names it, whatever the case of its module or of a value" {
                let slots declarations parameter receiver =
                    let f name call = $"let {name} ({parameter}: Store) (x: int) (y: int) =\n    let z = {receiver}{call} (x * y + 2)\n    let w = z * z + x - y\n    w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\n" + declarations + f "a" "Save" + f "b" "Load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                let types = "type Save (n: int) = class end\ntype Load (n: int) = class end\n"
                let within name = $"module {name} =\n    type Save (n: int) = class end\n    type Load (n: int) = class end\n"
                let called, constructed = [ [ [ "Save" ], []; [ "Load" ], [] ] ], [ [ [], [ "Save" ]; [], [ "Load" ] ] ]
                Check.equal (slots (within "garden") "s" "garden.") constructed "a lowercase module"
                Check.equal (slots (within "Garden") "s" "Garden.") constructed "a capitalized module"
                Check.equal (slots (within "Garden") "s" "M.Garden.") constructed "a longer path"
                Check.equal (slots (within "Garden") "s" "global.M.Garden.") constructed "a path from the top"
                Check.equal (slots types "S" "S.") called "a capitalized parameter"
                Check.equal (slots (within "S") "S" "S.") called "a parameter that hides a module"
                Check.equal (slots types "s" "Sea.") called "a module that is not the type's"
            }
            test "an F# type is constructed through an AutoOpen module, a module abbreviation or an augmentation" {
                let slots declarations receiver first second =
                    let f name call = $"    let {name} (x: int) (y: int) =\n        let z = {receiver}.{call} (x * y + 2)\n        let w = z * z + x - y\n        w * 3 + z - 1\n"
                    (analyze [ "A.fs", "namespace Shop\n" + declarations + "module Use =\n" + f "a" first + f "b" second ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                let types = "    type Save (n: int) = class end\n    type Load (n: int) = class end\n"
                let constructed = [ [ [], [ "Save" ]; [], [ "Load" ] ] ]
                Check.equal (slots ("[<AutoOpen>]\nmodule Types =\n" + types) "Shop" "Save" "Load") constructed "AutoOpen"
                Check.equal (slots ("[<AutoOpen>]\nmodule Types =\n    [<AutoOpen>]\n    module Inner =\n" + types.Replace ("    ", "        ")) "Shop.Types" "Save" "Load") constructed "AutoOpen in AutoOpen"
                Check.equal (slots ("module Types =\n" + types) "Shop" "Save" "Load") [ [ [ "Save" ], []; [ "Load" ], [] ] ] "not opened"
                Check.equal (slots ("module Garden =\n" + types + "module G = Garden\n") "G" "Save" "Load") constructed "abbreviation"
                let augmented = "module Ext =\n    type System.Random with\n        member _.One = 1\n    type System.Version with\n        member _.One = 1\n"
                Check.equal (slots augmented "System" "Random" "Version") [ [ [], [ "Random" ]; [], [ "Version" ] ] ] "augmentation"
            }
            test "an F# function named like a record, or reached by the path of a class, is called" {
                let slots definition receiver =
                    let declared name = $"    type {name} {definition}\n    let {name} (n: int) = n\n"
                    let f name call = $"    let {name} (x: int) (y: int) =\n        let z = {receiver}{call} (x * y + 2)\n        let w = z * z + x - y\n        w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\nmodule Garden =\n" + declared "Save" + declared "Load" + f "a" "Save" + f "b" "Load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                for what, definition, receiver in [ "record", "= { N: int }", ""; "qualified record", "= { N: int }", "Garden."; "qualified class", "(n: int) = class end", "Garden." ] do
                    Check.equal (slots definition receiver) [ [ [ "Save" ], []; [ "Load" ], [] ] ] what
            }
            test "an F# comparison operator applied as a function is more than forwarding" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count body = (analyze [ "A.fs", "module M\n" + String.concat "" [ for f in [ "save"; "load" ] -> $"let {f}All (x: int) =\n    {body f}\n" ] ]).ParameterizedBodies.Length
                for op in [ "<"; ">"; "<=" ] do
                    Check.equal (count (fun f -> $"{f} ({args}) |> ({op}) 0")) 1 $"piped into {op}"
                    Check.equal (count (fun f -> $"({op}) ({f} ({args})) 0")) 1 $"{op} applied"
            }
            test "a VB name declared in a block or query is a local there only" {
                let calls before =
                    let f call = $"Function {call}All(n As Integer, jag As Integer()()) As Integer\n{before call}\nReturn {call}(n) + n * 2 + n * 3 + n * 4\nEnd Function\n"
                    let r = analyze [ "A.vb", "Class Box\n" + f "Save" + f "Load" + "End Class\n" ]
                    r.ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map _.Calls), r.RepeatedBodies.Length
                for what, before in
                    [ "If", (fun c -> $"If n > 0 Then\nDim {c} = jag(0)\nn = {c}(0)\nEnd If")
                      "Else", (fun c -> $"If n > 0 Then\nn = 1\nElse\nDim {c} = jag(0)\nn = {c}(0)\nEnd If")
                      "For Each", (fun c -> $"For Each {c} In jag\nn += {c}(0)\nNext")
                      "While", (fun c -> $"While n > 0\nDim {c} = jag(0)\nn = {c}(0)\nEnd While")
                      "Using", (fun c -> $"Using {c} = jag(0)\nn = {c}(0)\nEnd Using")
                      "Try", (fun c -> $"Try\nDim {c} = jag(0)\nn = {c}(0)\nCatch\nEnd Try")
                      "query", (fun c -> $"Dim q = From {c} In jag Select {c}(0)") ] do
                    Check.equal (calls before) ([ [ [ "Save" ]; [ "Load" ] ] ], 0) what
                Check.equal (calls (fun c -> $"Dim {c} = jag(0)")) ([], 1) "a local of the whole body"
            }
            test "a VB lambda's parameter is indexed inside the lambda only" {
                let calls name inside =
                    let f call = $"Function {call}All(n As Integer) As Integer\nDim f = Function({name call} As Integer()) {inside call}\nReturn {call}(n) + n * 2 + n * 3 + n * 4\nEnd Function\n"
                    (analyze [ "A.vb", "Class Box\n" + f "Save" + f "Load" + "End Class\n" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                let called = [ [ [ "Save" ]; [ "Load" ] ] ]
                Check.equal (calls (fun _ -> "q") (fun _ -> "q(0)")) called "another name"
                Check.equal (calls id (fun c -> $"{c}(0)")) called "the method's name"
                Check.equal (calls (fun c -> c.ToUpperInvariant ()) (fun c -> $"{c}(0)")) called "the method's name in another case"
            }
            test "a name is a local only where the compiler sees one: C#" {
                let groups body =
                    let f name call = $"int {name}(int n, int[] xs) {{ {body call} }}\n"
                    let r = analyze [ "A.cs", "class Box {\n" + f "A" "Save" + f "B" "Load" + "}" ]
                    r.ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map _.Calls), r.RepeatedBodies |> List.map _.Match
                let sum call = $"return {call}(n) + n * 2 + n * 3 + n * 4 + n * 5;"
                for what, before in
                    [ "block", (fun c -> $"if (n > 0) {{ int {c} = 0; n = {c}; }}")
                      "else", (fun c -> $"if (n > 0) {{ int {c} = 0; }} else {{ n = {c}(n); }}")
                      "for", (fun c -> $"for (int {c} = 0; {c} < n; {c}++) {{ n += {c}; }}")
                      "foreach", (fun c -> $"foreach (var {c} in xs) {{ n += {c}; }}")
                      "catch", (fun c -> $"try {{ n++; }} catch (E {c}) {{ n = {c}.Code; }}")
                      "lambda", (fun c -> $"System.Func<int, int> g = {c} => {c} + 1;")
                      "query", (fun c -> $"var q = from {c} in xs select {c} + 1;")
                      "join into", (fun c -> $"var q = from a in xs join b in xs on a equals b into {c} select {c};") ] do
                    Check.equal (groups (fun c -> before c + " " + sum c)) ([ [ [ "Save" ]; [ "Load" ] ] ], []) what
                Check.equal (groups (fun c -> $"System.Func<int, int> {c} = q => q; " + sum c)) ([], [ Exact ]) "a delegate of the body"
                Check.equal (groups (fun c -> $"F({c} => {{ if ({c} > 1) {{ G({c}); }} return {c}(n) + n * 2 + n * 3; }}); return n;")) ([], [ Exact ]) "a lambda's own parameter"
                Check.equal (groups (fun c -> $"System.Func<int, int> g = {c} => {c} + 1; return {c}<int>(n) + n * 2 + n * 3 + n * 4;")) ([ [ [ "Save" ]; [ "Load" ] ] ], []) "a generic call after a lambda"
            }
            test "a C# indexer's parameter is a local in its accessors and arrow body" {
                let result members body =
                    let c name p call = $"class {name} {{ int[] _rows; {members} int this[int {p}] {body p call} }}\n"
                    let r = analyze [ "A.cs", c "TA" "row" "Save" + c "TB" "col" "Load" ], analyze [ "A.cs", c "TA" "row" "Save" + c "TB" "col" "Save" ]
                    (fst r).ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map _.Calls), (snd r).RepeatedBodies |> List.map _.Match
                let sum p call = $"{call}(_rows[{p}], {p}) + {p} * 2 + {p} * 3 + {p} * 4"
                for what, body in
                    [ "accessor", (fun p call -> $"{{ get {{ if ({p} > 3) return {p}; return {sum p call}; }} }}")
                      "arrow", (fun p call -> $"=> {sum p call};") ] do
                    for members in [ ""; "int row, col;" ] do
                        Check.equal (result members body) ([ [ [ "Save" ]; [ "Load" ] ] ], [ Exact ]) $"{what}, {members}"
            }
            test "a name is a local only where the compiler sees one: VB" {
                let groups body =
                    let f name call = $"Function {name}(n As Integer, jag As Integer()()) As Integer\n{body call}\nReturn n * 2 + n * 3 + n * 4 + n * 5\nEnd Function\n"
                    let r = analyze [ "A.vb", "Class Box\n" + f "A" "Save" + f "B" "Load" + "End Class\n" ]
                    r.ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map _.Calls), r.RepeatedBodies |> List.map _.Match
                for what, body in
                    [ "Else", (fun c -> $"If n > 0 Then\nDim {c} = jag(0)\nn = {c}(0)\nElse\nn = {c}(n)\nEnd If")
                      "ElseIf", (fun c -> $"If n > 0 Then\nDim {c} = jag(0)\nn = {c}(0)\nElseIf {c}(n) > 0 Then\nn = 1\nEnd If")
                      "Catch", (fun c -> $"Try\nDim {c} = jag(0)\nn = {c}(0)\nCatch\nn = {c}(n)\nEnd Try")
                      "Finally", (fun c -> $"Try\nDim {c} = jag(0)\nn = {c}(0)\nFinally\nn = {c}(n)\nEnd Try")
                      "another Case", (fun c -> $"Select Case n\nCase 1\nDim {c} = jag(0)\nn = {c}(0)\nCase {c}(n)\nn = {c}(n)\nEnd Select")
                      "Loop While", (fun c -> $"Do\nDim {c} = jag(0)\nn = {c}(0)\nLoop While {c}(n) > 0")
                      "a generic call after a lambda", (fun c -> $"Dim f = Function({c} As Integer()) {c}(0)\nn = {c}(Of Integer)(n)") ] do
                    Check.equal (groups body) ([ [ [ "Save" ]; [ "Load" ] ] ], []) what
                for what, body in
                    [ "the If's line", (fun c -> $"Dim {c} = jag(0)\nIf {c}(0) > 1 Then\nn = 1\nElseIf {c}(1) > 2 Then\nn = {c}(2)\nEnd If")
                      "loops' lines", (fun c -> $"Dim {c} = jag(0)\nDo\nn = {c}(0)\nLoop While {c}(1) > 0\nWhile {c}(2) > 0\nn = 1\nEnd While")
                      "For's variable", (fun c -> $"For {c} = 1 To 3\nn += {c}\nNext {c}")
                      "Catch's When", (fun c -> $"Try\nn = 1\nCatch {c} As E When {c}.Code > 1\nn = {c}.Code\nEnd Try") ] do
                    Check.equal (groups body) ([], [ Exact ]) what
            }
            test "names in deeply nested lambdas are told apart, and in seconds" {
                let depth = 24
                let cs core = String.concat "" [ for i in 0 .. depth -> $"G(() => {{ int x{i} = n; H(x{i});\n" ] + core + String.replicate (depth + 1) "});"
                let vb core = String.concat "" [ for i in 0 .. depth -> $"G(Sub()\nDim x{i} = n\nH(x{i})\n" ] + core + String.replicate (depth + 1) "\nEnd Sub)"
                let groups path body first second =
                    let f name call =
                        if path = "A.cs" then $"int {name}(int n) {{\n{cs (body call)}\nreturn n; }}\n"
                        else $"Function {name}(n As Integer) As Integer\n{vb (body call)}\nReturn n\nEnd Function\n"
                    let code = f "A" first + f "B" second
                    let r = analyze [ path, (if path = "A.cs" then "class Box {\n" + code + "}" else "Class Box\n" + code + "End Class\n") ]
                    r.ParameterizedBodies.Length, r.RepeatedBodies |> List.map _.Match
                let watch = System.Diagnostics.Stopwatch.StartNew ()
                Check.equal (groups "A.cs" (fun c -> $"int {c} = n; H({c});") "p" "q") (0, [ Exact ]) "C#: a renamed local"
                Check.equal (snd (groups "A.cs" (fun c -> $"if (n > 0) {{ int {c} = n; H({c}); }} H({c}(n));") "Save" "Load")) [] "C#: another method"
                Check.equal (groups "A.vb" (fun c -> $"Dim {c} = n\nH({c})") "p" "q") (0, [ Exact ]) "VB: a renamed local"
                Check.equal (snd (groups "A.vb" (fun c -> $"If n > 0 Then\nDim {c} = n\nH({c})\nEnd If\nH({c}(n))") "Save" "Load")) [] "VB: another method"
                Check.isLessThan watch.Elapsed.TotalSeconds 30.0 "asking the model at each depth doubles with it"
            }
            test "thousands of locals and chained lambdas are read in linear time" {
                let count = 6000
                let locals = String.concat "\n" [ for i in 1 .. count -> $"int v{i} = n; H(v{i}, v{max 1 (i - 1)}, n);" ]
                let chain = String.replicate 1600 ".M(Function(q) q.A + 1)"
                let watch = System.Diagnostics.Stopwatch.StartNew ()
                for path, source in
                    [ "A.cs", $"class C {{ int F(int n) {{\n{locals}\nreturn n; }} }}"
                      "A.vb", $"Class C\nFunction F(s As S) As Object\nReturn s{chain}\nEnd Function\nEnd Class\n" ] do
                    Check.isEmpty (analyze [ path, source ]).Errors path
                Check.isLessThan watch.Elapsed.TotalSeconds 30.0 "asking the model for each took a minute"
            }
            test "a VB name declared on a line of its block is a local on that line" {
                let groups pre body first second =
                    let f name c = $"Function {name}(n As Integer, xs As Integer()()) As Integer\n{body c}\nReturn n * 2 + n * 3 + n * 4 + n * 5\nEnd Function\n"
                    let r = analyze [ "A.vb", "Class Box\n" + pre + f "A" first + f "B" second + "End Class\n" ]
                    r.ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map _.Calls), r.RepeatedBodies |> List.map _.Match
                for what, body in
                    [ "ElseIf's lambda", (fun c -> $"If n > 0 Then\nn = 1\nElseIf xs.Any(Function({c}) {c}(0) > 2) Then\nn = 2\nEnd If")
                      "Loop's lambda", (fun c -> $"Do\nn = 1\nLoop While xs.Any(Function({c}) {c}(0) > 2)")
                      "With's lambda", (fun c -> $"With xs.First(Function({c}) {c}(0) > 2)\nn = .Length\nEnd With")
                      "ElseIf's query", (fun c -> $"If n > 0 Then\nn = 1\nElseIf (From {c} In xs Where {c}.Length > 2).Any() Then\nn = 2\nEnd If")
                      "With's query", (fun c -> $"With (From {c} In xs Where {c}.Length > 2).First()\nn = .Length\nEnd With") ] do
                    Check.equal (groups "" body "p" "q") ([], [ Exact ]) what
                    Check.equal (groups "Private Price, Cost As Integer\n" body "price" "cost") ([], [ Exact ]) $"{what}, named like fields"
                for what, line in [ "To", (fun c -> $"For i = 1 To {c}"); "Step", (fun c -> $"For i = 1 To 9 Step {c}"); "In", (fun c -> $"For Each i In {c}") ] do
                    let body c = $"If n > 0 Then\nDim {c} = 2\nn = {c}\nEnd If\n{line c}\nn += 1\nNext"
                    Check.equal (groups "" body "Save" "Load") ([], []) $"a For's {what} reads another name than its variable"
            }
            test "an F# member named like a compile-time operator is called" {
                let calls declarations receiver first second =
                    let f name call = $"let {name} (s: Store) (x: int) (y: int) =\n    let z = {receiver}{call} (x * y + 2)\n    let w = z * z + x - y\n    w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\n" + declarations + f "a" first + f "b" second ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                for intrinsic in [ "nameof"; "typeof"; "sizeof"; "defaultof" ] do
                    Check.equal (calls "" "s." intrinsic "load") [ [ [ intrinsic ]; [ "load" ] ] ] $"a parameter's {intrinsic}"
                Check.equal (calls "" "(find s)." "nameof" "load") [ [ [ "find"; "nameof" ]; [ "find"; "load" ] ] ] "a result's"
                Check.equal (calls "module Store =\n    let nameof (x: int) = x\n    let load (x: int) = x\n" "Store." "nameof" "load") [ [ [ "nameof" ]; [ "load" ] ] ] "a module's"
                Check.isEmpty (calls "" "" "nameof" "load") "the operator"
                Check.isEmpty (calls "" "Operators." "nameof" "load") "the operator by its module"
            }
            test "C#: one call on names, member reads and literals forwards, anything more doesn't" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count body =
                    let f call = $"async Task<object> {call}All(int x, int y, Other s, int[] xs) {{ {body call} }}\n"
                    (analyze [ "A.cs", "class S {\n" + f "Save" + f "Load" + "}" ]).ParameterizedBodies.Length
                for what, body in
                    [ "a statement", (fun f -> $"{f}({args});")
                      "a statement and a bare return", (fun f -> $"{f}({args}); return;")
                      "awaited and cast", (fun f -> $"return (string)(await {f}({args}));")
                      "through a path", (fun f -> $"return this._bed.Rows.{f}({args});")
                      "a cast receiver and argument", (fun f -> $"return ((Bed)s.A).{f}((string)x, {args});")
                      "cast literals", (fun f -> $"return {f}((string)null, (byte)1, (string)default, (long)-1, n as object, {args});")
                      "as and checked", (fun f -> $"return checked({f}(checked((int)y), {args})) as string;")
                      "through ?.", (fun f -> $"_log?.Rows.{f}(s?.A?.B, {args});")
                      "sizeof, a string without holes and a stray semicolon", (fun f -> $"{f}(sizeof(int), $\"abc\", {args});;")
                      "literals", (fun f -> $"return {f}(1, -1, \"a\", 'c', null, default, true, default(int), typeof(int), nameof(x), {args});")
                      "member reads", (fun f -> $"return {f}(s.A.B, this.C, int.MaxValue, (s!.D), {args});")
                      "tuples, named, ref and out", (fun f -> $"return {f}((x, s.A), {args}, b: x, c: ref x, d: out x, e: out var z);")
                      "an array type argument", (fun f -> $"return {f}<int[]>({args});")
                      "nullable, tuple and nested type arguments", (fun f -> $"return {f}<int?, int[,], (int, string), List<List<int?>>>({args});") ] do
                    Check.equal (count body) 0 what
                for what, body in
                    [ "a second call", (fun f -> $"return {f}(s.Get(), {args});")
                      "a second call through ?.", (fun f -> $"return s?.Get().{f}({args});")
                      "an awaited argument", (fun f -> $"return {f}(await s, {args});")
                      "a string with a hole", (fun f -> $"return {f}($\"a{{x}}\", {args});")
                      "a call on a call", (fun f -> $"return s.Get().{f}({args});")
                      "two statements", (fun f -> $"x = y; return {f}({args});")
                      "an operator", (fun f -> $"return {f}(x + y, {args});")
                      "a negation", (fun f -> $"return !{f}({args});")
                      "a comparison", (fun f -> $"return {f}({args}) > 0;")
                      "an index", (fun f -> $"return {f}(xs[0], {args});")
                      "an indexed result", (fun f -> $"return {f}({args})[0];")
                      "a conditional", (fun f -> $"return {f}(x > 0 ? x : y, {args});")
                      "a lambda", (fun f -> $"return {f}(q => q, {args});")
                      "new", (fun f -> $"return {f}(new Box(), {args});")
                      "throw", (fun f -> $"throw {f}({args});")
                      "yield", (fun f -> $"yield return {f}({args});")
                      "an assignment", (fun f -> $"x = {f}({args});") ] do
                    Check.equal (count body) 1 what
            }
            test "VB: one call on names, member reads and literals forwards, anything more doesn't" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count body =
                    let f call = $"Async Function {call}All(x As Integer, y As Integer, s As Other, xs As Integer()) As Object\n{body call}\nEnd Function\n"
                    (analyze [ "A.vb", "Class S\nPrivate _rows As Integer()\n" + f "Save" + f "Load" + "End Class\n" ]).ParameterizedBodies.Length
                for what, body in
                    [ "a statement", (fun f -> $"{f}({args})")
                      "Call", (fun f -> $"Call {f}({args})")
                      "a statement and an exit", (fun f -> $"{f}({args})\nExit Function")
                      "awaited and cast", (fun f -> $"Return DirectCast(Await {f}({args}), String)")
                      "a cast receiver and argument", (fun f -> $"Return DirectCast(s.A, Bed).{f}(CInt(x), {args})")
                      "CStr", (fun f -> $"Return CStr({f}({args}))")
                      "literals", (fun f -> $"Return {f}(1, -1, \"a\", Nothing, True, GetType(Integer), NameOf(x), {args})")
                      "member reads and named", (fun f -> $"Return Me.Bed.{f}(s.A.B, Me.C, Integer.MaxValue, {args}, b:=x)")
                      "tuples, omitted and AddressOf", (fun f -> $"Return {f}((x, y), , AddressOf s.Go, {args})")
                      "cast literals", (fun f -> $"Return {f}(CType(Nothing, String), CLng(1), CLng(-1), {args})")
                      "through ?.", (fun f -> $"s?.Rows.{f}(s?.A, $\"abc\", {args})")
                      "type arguments", (fun f -> $"Return {f}(Of Integer(), Integer?, List(Of Integer?))({args})") ] do
                    Check.equal (count body) 0 what
                for what, body in
                    [ "a second call", (fun f -> $"Return {f}(s.Pick(1), {args})")
                      "an awaited argument", (fun f -> $"Return {f}(Await s, {args})")
                      "two statements", (fun f -> $"x = y\nReturn {f}({args})")
                      "On Error Resume Next", (fun f -> $"On Error Resume Next\n{f}({args})")
                      "an operator", (fun f -> $"Return {f}(x + y, {args})")
                      "a comparison", (fun f -> $"Return {f}({args}) = 0")
                      "a local's index", (fun f -> $"Return {f}(xs(0), {args})")
                      "a conditional", (fun f -> $"Return {f}(If(x > 0, x, y), {args})")
                      "a lambda", (fun f -> $"Return {f}(Function(q) q, {args})")
                      "New", (fun f -> $"Return {f}(New Box(), {args})")
                      "Throw", (fun f -> $"Throw {f}({args})")
                      "Yield", (fun f -> $"Yield {f}({args})") ] do
                    Check.equal (count body) 1 what
            }
            test "an F# module abbreviation is followed through others, and seen in its own module only" {
                let types = "module Garden =\n    type Save (n: int) = class end\n    type Load (n: int) = class end\n"
                let functions = "module Tools =\n    let Save (n: int) = n\n    let Load (n: int) = n\n"
                let body (indent: string) receiver =
                    String.concat "" [ for name, call in [ "a", "Save"; "b", "Load" ] -> $"{indent}let {name} (x: int) (y: int) =\n{indent}    let z = {receiver}.{call} (x * y + 2)\n{indent}    let w = z * z + x - y\n{indent}    w * 3 + z - 1\n" ]
                let slots source =
                    (analyze [ "A.fs", "module M\n" + types + functions + source ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Calls, i.Types))
                let called, constructed = [ [ [ "Save" ], []; [ "Load" ], [] ] ], [ [ [], [ "Save" ]; [], [ "Load" ] ] ]
                Check.equal (slots ("module G = Garden\nmodule H = G\nmodule I = H\n" + body "" "I")) constructed "a chain"
                Check.equal (slots ("module G = M\nmodule H = G.Garden\n" + body "" "H")) constructed "a chain through a path"
                Check.equal (slots ("module G = M\nmodule G = G.Garden\n" + body "" "G")) constructed "a name abbreviated anew from itself"
                Check.equal (slots ("module G = G\n" + body "" "G")) called "itself"
                let inA receiver after = "module A =\n    module G = Garden\n" + body "    " receiver + after
                Check.equal (slots (inA "G" "module B =\n    module G = Tools\n")) constructed "another module's, after"
                Check.equal (slots ("module G = Tools\n" + inA "G" "")) constructed "an inner one"
                Check.equal (slots ("module A =\n    module G = Garden\n    let x = 1\nmodule B =\n    module G = Tools\n" + body "    " "G")) called "another module's, before"
                Check.equal (slots ("module G = Tools\nmodule A =\n    module G = Garden\n    let x = 1\n" + body "" "G")) called "an outer one, after the inner"
                Check.equal (slots ("module G = global.M.Garden\nmodule H = G\n" + body "" "H")) constructed "a path from the top"
                let nearer = "module G = Tools\nmodule A =\n    module G =\n        type Save (n: int) = class end\n        type Load (n: int) = class end\n"
                Check.equal (slots (nearer + body "    " "G")) constructed "a nearer module of the abbreviation's name"
                let own = "module Other =\n    module G =\n        type Save (n: int) = class end\n        type Load (n: int) = class end\n"
                Check.equal (slots (own + "module G = Tools\n" + body "" "G")) called "an abbreviation named like a module out of reach"
                Check.equal (slots (own + "module G = External.Tools\n" + body "" "G")) called "one of another file's module"
                Check.equal (slots ("module G = Garden\nmodule G =\n    let extra = 1\n" + body "" "G")) constructed "a module of its name that lacks the type"
                Check.equal (slots ("module Empty =\n    let extra = 1\nmodule G = Garden\nmodule A =\n    module G = Empty\n" + body "    " "G")) constructed "a nearer abbreviation that lacks the type"
                Check.equal (slots (String.replicate 40 "module G = G\n" + body "" "G")) called "a name abbreviated anew many times"
            }
            test "an F# function named like a compile-time operator, in a module named like theirs, is called" {
                let calls header receiver =
                    let f name call = $"let {name} (x: int) (y: int) =\n    let z = {receiver}{call} (x * y + 2)\n    let w = z * z + x - y\n    w * 3 + z - 1\n"
                    (analyze [ "A.fs", header + f "a" "nameof" + f "b" "load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                let called = [ [ [ "nameof" ]; [ "load" ] ] ]
                let own = "module Shop.Operators\nlet nameof (x: int) = x\nlet load (x: int) = x\n"
                Check.equal (calls own "Shop.Operators.") called "by its path"
                Check.equal (calls own "global.Shop.Operators.") called "from the top"
                Check.equal (calls (own + "module O = Shop.Operators\n") "O.") called "by an abbreviation"
                Check.equal (calls (own + "module O = global.Shop.Operators\n") "O.") called "by an abbreviation from the top"
                Check.isEmpty (calls own "Microsoft.FSharp.Core.Operators.") "FSharp.Core's beside it"
                Check.isEmpty (calls "module M\nmodule O = Microsoft.FSharp.Core.Operators\n" "O.") "FSharp.Core's by an abbreviation"
            }
            test "an F# nameof is the operator only where its path leads to FSharp.Core" {
                let calls source receiver =
                    let f name call = $"    let {name} (x: int) (y: int) =\n        let z = {receiver}{call} (x * y + 2)\n        let w = z * z + x - y\n        w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\n" + source + "module Use =\n" + f "a" "nameof" + f "b" "load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                let called = [ [ [ "nameof" ]; [ "load" ] ] ]
                let own = "module Operators =\n    let nameof (x: int) = x\n"
                let within = "module Shop =\n    module Operators =\n        let nameof (x: int) = x\n"
                Check.equal (calls "module O = Shop.Operators\n" "O.") called "another file's by an abbreviation"
                Check.equal (calls "" "Shop.Operators.") called "another file's by its path"
                Check.equal (calls own "Operators.") called "a module in scope"
                Check.equal (calls within "Shop.Operators.") called "a nested module by its path"
                Check.isEmpty (calls within "Operators.") "a module out of reach hides nothing"
                Check.isEmpty (calls ("module Operators =\n    let other = 1\n" + within) "Operators.") "nor does one in scope without it"
                for path in [ "Core."; "FSharp.Core."; "Microsoft.FSharp.Core."; "global.Microsoft.FSharp.Core." ] do
                    Check.isEmpty (calls within $"{path}Operators.") path
            }
            test "an F# nameof from the top is the operator only by FSharp.Core's whole path" {
                let calls source receiver =
                    let f name call = $"    let {name} (x: int) (y: int) =\n        let z = {receiver}{call} (x * y + 2)\n        let w = z * z + x - y\n        w * 3 + z - 1\n"
                    (analyze [ "A.fs", source + "module Use =\n" + f "a" "nameof" + f "b" "load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                let called = [ [ [ "nameof" ]; [ "load" ] ] ]
                for path in [ "Operators"; "Core.Operators" ] do
                    Check.equal (calls "module M\n" $"global.{path}.") called path
                    Check.equal (calls $"module M\nmodule O = global.{path}\n" "O.") called $"{path} by an abbreviation"
                for path in [ "Operators"; "Core.Operators"; "FSharp.Core.Operators"; "global.FSharp.Core.Operators"; "global.Microsoft.FSharp.Core.Operators" ] do
                    Check.isEmpty (calls $"module M\nmodule O = {path}\n" "O.") $"{path} by an abbreviation"
            }
            test "an F# nameof of the nearest abbreviation or module in scope is called" {
                let calls source receiver =
                    let f name call = $"    let {name} (x: int) (y: int) =\n        let z = {receiver}{call} (x * y + 2)\n        let w = z * z + x - y\n        w * 3 + z - 1\n"
                    (analyze [ "A.fs", source + f "a" "nameof" + f "b" "load" ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                let called = [ [ [ "nameof" ]; [ "load" ] ] ]
                let core, shop = "module O = Microsoft.FSharp.Core.Operators\n", "module O = Shop.Operators\n"
                Check.equal (calls $"module M\n{core}module Use =\n    {shop}" "O.") called "another file's inside FSharp.Core's"
                Check.isEmpty (calls $"module M\n{shop}module Use =\n    {core}" "O.") "FSharp.Core's inside another file's"
                Check.isEmpty (calls "module M\nmodule O =\n    let other = 1\nmodule Use =\n    module O = Operators\n" "O.") "past a module without it"
                Check.isEmpty (calls $"module M\nmodule X =\n    let other = 1\n{core}module Use =\n    module O = X\n" "O.") "past an abbreviation of a module without it"
                let declaring name = $"module {name} =\n    let nameof (x: int) = x\n"
                let o, operators, x = declaring "O", declaring "Operators", declaring "X"
                Check.isEmpty (calls $"module M\n{o}module Use =\n    {core}" "O.") "FSharp.Core's inside a module of this file"
                Check.isEmpty (calls $"module M\n{operators}module Use =\n    module Operators = Microsoft.FSharp.Core.Operators\n" "Operators.") "the same, named like FSharp.Core's"
                Check.equal (calls $"module M\n{x}{core}module Use =\n    module O = X\n" "O.") called "a module of this file inside FSharp.Core's"
                let own = "module Operators =\n    let nameof (x: int) = x\nmodule Use =\n"
                Check.equal (calls ("namespace global\n" + own) "Operators.") called "a module at the top"
                Check.equal (calls ("namespace Core\n" + own) "Operators.") called "a module of a namespace Core"
                Check.isEmpty (calls ("namespace Core\n" + own) "Core.Operators.") "FSharp.Core's by a path that starts at Core"
                Check.isEmpty (calls "namespace global\nmodule Use =\n" "Operators.") "one not declared"
            }
            test "an F# function whose name starts like an operator's is called" {
                let calls first second =
                    let f name call = $"let {name} (x: int) (y: int) =\n    let z = {call} (x * y + 2)\n    let w = z * z + x - y\n    w * 3 + z - 1\n"
                    (analyze [ "A.fs", "module M\n" + f "a" first + f "b" second ]).ParameterizedBodies
                    |> List.map (fun g -> g.Instances |> List.map _.Calls)
                Check.equal (calls "op_save" "op_load") [ [ [ "op_save" ]; [ "op_load" ] ] ] "functions"
                Check.equal (calls "op_Save" "op_Load") [ [ [ "op_Save" ]; [ "op_Load" ] ] ] "capitalized"
                Check.isEmpty (calls "(~-)" "(~~~)") "operators"
                Check.isEmpty (calls "Money.op_AdditionAssignment" "Money.op_CheckedSubtractionAssignment") "operators that assign"
                Check.isEmpty (calls "Money.op_MultiplicationAssignment" "Money.op_CheckedMultiplicationAssignment") "C#'s *="
                Check.isEmpty (calls "Money.op_Increment" "Money.op_UnsignedRightShift") "operators F# has no symbol for"
                Check.isEmpty (calls "System.Decimal.op_Explicit" "System.Decimal.op_Implicit") "conversions"
                Check.isEmpty (calls "System.Int128.op_CheckedAddition" "System.Int128.op_CheckedSubtraction") "checked operators"
                Check.isEmpty (calls "Money.op_Exponent" "Money.op_Like") "VB's operators"
                Check.isEmpty (calls "(+) 1" "(>=>) 1") "operators of two"
            }
            test "an F# call given its arguments in steps is a forwarder" {
                let args = String.concat ", " (List.replicate 14 "x")
                let count body = (analyze [ "A.fs", "module M\n" + String.concat "" [ for f in [ "save"; "load" ] -> $"let {f}All (x: int) (y: int) =\n    {body f}\n" ] ]).ParameterizedBodies.Length
                for what, body in
                    [ "in parentheses", (fun f -> $"({f} x) ({args})")
                      "in two pairs", (fun f -> $"(({f} x) y) ({args})")
                      "typed", (fun f -> $"({f} x: Args -> int) ({args})")
                      "piped into", (fun f -> $"({args}) |> ({f} x) y")
                      "a pipe in parentheses", (fun f -> $"(x |> {f}) ({args})") ] do
                    Check.equal (count body) 0 what
                for what, body in
                    [ "an operator in the first step", (fun f -> $"({f} (x + y)) ({args})")
                      "a call in the first step", (fun f -> $"({f} (abs x)) ({args})")
                      "composed", (fun f -> $"({f} x >> id) ({args})") ] do
                    Check.equal (count body) 1 what
            }
            test "F#: one call on names, member reads and literals forwards, anything more doesn't" {
                let args = String.concat ", " (List.replicate 12 "x")
                let count body =
                    let f call = $"let {call}All (x: int) (y: int) (s: Other) (xs: int list) =\n    {body call}\n"
                    (analyze [ "A.fs", "module M\n" + f "save" + f "load" ]).ParameterizedBodies.Length
                for what, body in
                    [ "curried", (fun f -> $"{f} x y ({args})")
                      "through a path", (fun f -> $"s.Bed.{f} ({args})")
                      "literals", (fun f -> $"{f} (1, -1, \"a\", null, true, (), nameof x, typeof<int>, {args})")
                      "cast literals", (fun f -> $"{f} ((upcast x), (1 :> obj), (null : string), {args})")
                      "a qualified nameof and a string without holes", (fun f -> $"{f} (Operators.nameof x, $\"abc\", {args})")
                      "member reads, tuples and named", (fun f -> $"s.{f} (s.A.B, (x, y), {args}, b = x, c = s.A)")
                      "piped into, partly applied", (fun f -> $"({args}) |> {f} x y")
                      "cast", (fun f -> $"{f} ({args}) :> obj")
                      "a cast receiver and argument", (fun f -> $"(s :> Bed).{f} ((y :> obj), {args})")
                      "type arguments", (fun f -> $"{f}<int[], List<List<int>>, int * int> ({args})") ] do
                    Check.equal (count body) 0 what
                for what, body in
                    [ "a second call", (fun f -> $"{f} (abs x, {args})")
                      "a second pipe", (fun f -> $"({args}) |> {f} |> ignore")
                      "an operator", (fun f -> $"{f} (x + y, {args})")
                      "a comparison", (fun f -> $"{f} ({args}) > 0")
                      "a comparison as an argument", (fun f -> $"{f} (1 = y, {args})")
                      "an index", (fun f -> $"{f} (xs.[0], {args})")
                      "a list", (fun f -> $"{f} ([ x ], {args})")
                      "a shorthand lambda", (fun f -> $"{f} (_.Name, {args})")
                      "lazy", (fun f -> $"lazy ({f} ({args}))")
                      "a lambda", (fun f -> $"{f} ((fun q -> q), {args})")
                      "new", (fun f -> $"{f} (new Box (), {args})")
                      "a match", (fun f -> $"match x with _ -> {f} ({args})") ] do
                    Check.equal (count body) 1 what
            }
            test "a forwarder stays out however many arguments make it long" {
                let args = "\":\", sku, \":\", sku, \":\", sku, \":\", sku"
                let cs = $"class Orders {{ string Key(string sku) => string.Concat(\"key\", {args}); string Path(string sku) => string.Join(\"/\", {args}); }}"
                let vb = $"Class Orders\n    Function Key(sku As String) As String\n        Return Concat(\"key\", {args})\n    End Function\n    Function Path(sku As String) As String\n        Return Join(\"/\", {args})\n    End Function\nEnd Class"
                let fs = $"module M\nlet key (sku: string) = concat (\"key\", {args})\nlet path (sku: string) = join (\"/\", {args})\n"
                for path, source in [ "A.cs", cs; "A.vb", vb; "A.fs", fs ] do
                    Check.isEmpty (analyze [ path, source ]).ParameterizedBodies path
                let twice = $"class Orders {{ string Key(string sku) => Trim(string.Concat(\"key\", {args})); string Path(string sku) => Trim(string.Join(\"/\", {args})); }}"
                Check.equal (analyze [ "A.cs", twice ]).ParameterizedBodies.Length 1 "two calls are more than forwarding"
            }
            test "bodies of one type that swap its fields stay apart, whatever they call" {
                let cs name first second round = $"class {name} {{ decimal debit, credit; decimal {round}Total() => {round}({first} - {second}, 2) + Tax({first}) - Tax({second}) + 1; "
                let other first second round = $"decimal {round}Total() => {round}({first} - {second}, 2) + Tax({first}) - Tax({second}) + 1; }}\n"
                let groups source = (analyze [ "Ledger.cs", source ]).ParameterizedBodies
                Check.isEmpty (groups (cs "Ledger" "credit" "debit" "Round" + other "debit" "credit" "Floor")) "swapped"
                Check.isEmpty (groups (cs "Ledger" "credit" "debit" "Round" + other "fee" "credit" "Floor")) "a field that is none keeps its name"
                Check.isEmpty (groups (cs "Ledger" "credit" "debit" "Round" + "decimal fee; " + other "debit" "fee" "Floor")) "shifted"
                Check.equal (groups (cs "Ledger" "credit" "debit" "Round" + other "credit" "debit" "Floor")).Length 1 "the same fields"
                Check.equal (groups (cs "Ledger" "credit" "debit" "Round" + "decimal cost, fee; " + other "cost" "fee" "Floor")).Length 1 "other fields"
                let across = groups (cs "Ledger" "credit" "debit" "Round" + "}\n" + cs "Budget" "debit" "credit" "Floor" + "}\n")
                Check.equal (List.exactlyOne across).Instances.Length 2 "across types"
                let vb = "Class Ledger\n    Dim debit, credit As Decimal\n    Function A() As Decimal\n        Return Round(credit - debit, 2) + Tax(credit) - Tax(DEBIT) + 1\n    End Function\n    Function B() As Decimal\n        Return Floor(Debit - Credit, 2) + Tax(debit) - Tax(credit) + 1\n    End Function\nEnd Class"
                Check.isEmpty (analyze [ "Ledger.vb", vb ]).ParameterizedBodies "VB"
            }
            test "bodies under the floor are left out" {
                let files = [ "A.cs", """class A {
                    string One(Seed s) { Check(s); return Describe(s); }
                    string Two(Seed s) { Check(s); return Summarize(s); }
                }""" ]
                Check.isEmpty (analyze files).ParameterizedBodies "13 tokens"
                Check.equal (List.exactlyOne (short files).ParameterizedBodies).Instances.Length 2 ""
            }
            test "the floor is a whole number above 0" {
                for bad in [ 0.0; 1.5; -3.0 ] do
                    Check.isNonEmpty (Thresholds.problems (limit "parameterized-bodies" "min-tokens" bad)) (string bad)
                Check.isEmpty (Thresholds.problems (limit "parameterized-bodies" "min-tokens" 1.0)) ""
                Check.equal ((Thresholds.withDefaults Map.empty).ParameterizedTokens) 20.0 ""
            }
            test "test and generated files are left out unless asked for" {
                let code name = $"class {name} {{ void Go() {{ {name}Now(); {name}Now(); }} }}"
                let files = [ "A.cs", code "A"; "tests/B.cs", code "B"; "C.g.cs", code "C" ]
                Check.isEmpty (short files).ParameterizedBodies ""
                let all = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = true; IncludeGenerated = true; Thresholds = limit "parameterized-bodies" "min-tokens" 1.0 }
                Check.equal (List.exactlyOne all.ParameterizedBodies).Instances.Length 3 ""
            }
        ]
        testList "repeated bodies" [
            test "fields have their own slots, and new groups can overlap exact copies" {
                let files =
                    [ "Store.cs", """class Store(IStore primary) {
                        IStore port, spare;
                        IStore Output { get; }
                        Task A(Item x) => port.DeleteAsync(x);
                        Task B(Item y) => port.DeleteAsync(y);
                        Task C(Item x) => this.spare.DeleteAsync(x);
                        Task D(Item z) => Output.DeleteAsync(z);
                        Task E(Item key) => primary.DeleteAsync(key);
                    }""" ]
                let r = analyze files
                let exact, renamed = r.RepeatedBodies |> List.partition (fun g -> g.Match = Exact)
                Check.equal (List.exactlyOne exact).Definitions.Length 2 "original copies retained"
                let g = List.exactlyOne renamed
                Check.equal (g.TokenCount, g.Definitions.Length) (6, 5) "field, property and primary constructor"
                Check.equal (r.Summary.RepeatedBodies, r.Summary.FieldRenamedBodies) (1, 1) ""
                for report in [ Report.render r 10; Html.render r 10 ] do
                    Check.stringContains report "Fields renamed" ""
                    Check.stringContains report "Exact" ""
                use doc = JsonDocument.Parse (Json.render r)
                let summary = doc.RootElement.GetProperty("summary")
                Check.equal (summary.GetProperty("repeated_bodies").GetInt32 ()) 1 ""
                Check.equal (summary.GetProperty("field_renamed_bodies").GetInt32 ()) 1 ""
                let matches =
                    doc.RootElement.GetProperty("repeated_bodies").EnumerateArray ()
                    |> Seq.map (fun entry -> entry.GetProperty("match").GetString ()) |> List.ofSeq
                Check.equal matches [ "fields_renamed"; "exact" ] "rank by repeated tokens"
                let high = { Core.defaultOptions with Thresholds = limit "repeated-bodies" "min-tokens" 7.0 }
                Check.isEmpty (Core.analyzeFiles files high).RepeatedBodies "minimum covers both searches"
            }
            test "F# bodies that differ only in the self identifier's name are exact copies" {
                let body self = $"    member {self}.Total (xs: int list) = (xs |> List.map (fun x -> x * {self}.Value + 3) |> List.sum) - {self}.Value * 7\n"
                let source = "module A\ntype P(v: int) =\n    member this.Value = v\n" + body "this" + "type Q(v: int) =\n    member self.Value = v\n" + body "self"
                Check.equal (List.exactlyOne (analyze [ "A.fs", source ]).RepeatedBodies).Match Exact ""
            }
            test "F# getters are no repeated bodies, whatever they call self" {
                let source (body: string) =
                    "module A\ntype R(w: int, h: int) =\n    member self.W = w\n    member self.H = h\n"
                    + $"    member self.First = self.W{body}\n    member this.Second = this.H{body}\n"
                Check.isEmpty (analyze [ "A.fs", source "" ]).RepeatedBodies "getters"
                Check.isNonEmpty (analyze [ "A.fs", source " * 3 + 7" ]).RepeatedBodies "more than a getter"
            }
            test "thousands of bodies reading fields group in near-linear time" {
                let tokens name i = [| for text, role in [ name, BodyRole.Field; ".", BodyRole.Other; "Save", BodyRole.Call; "(", BodyRole.Other; "x", BodyRole.Local; ")", BodyRole.Other; "+", BodyRole.Other; string (i % 2), BodyRole.Other ] ->
                                          { Line = i; Text = text; Window = (if role = BodyRole.Local then WindowKind.Local else WindowKind.Content); Role = role } |]
                let body container name i : RepeatedBodies.Body =
                    { Place = place "A.cs" i i; Language = SourceLanguage.CSharp; Container = container; DeclaredIn = Map.empty; SelfQualifiers = Set.empty; Tokens = tokens name i; Spellings = Map.empty }
                let count = 20000
                for kind, name in [ "one field", (fun _ -> "port"); "a field each", (fun i -> $"port{i}") ] do
                    let clock = System.Diagnostics.Stopwatch.StartNew ()
                    let groups = (RepeatedBodies.find 4 [ for i in 1 .. count -> body $"C{i % 50}" (name i) i ]).Groups
                    Check.equal groups.Length 2 kind
                    Check.isTrue (clock.Elapsed.TotalSeconds < 5.0) $"{kind}: {clock.Elapsed}"
            }
            test "explicit and implicit access to the same field differ only in qualifiers" {
                let r = analyze [ "Store.cs", """class Store {
                    IStore port;
                    void A(int x) { this.port.Save(x); }
                    void B(int y) { port.Save(y); }
                }""" ]
                Check.equal (List.exactlyOne r.RepeatedBodies).Match QualifiersDiffer "same field"
            }
            test "a qualified copy joins the exact copies of its type, and counts apart from them" {
                let r = analyze [ "P.cs", """class P {
                    int x;
                    int A() { return this.x * 3 + 7; }
                    int B() { return x * 3 + 7; }
                    int C() { return x * 3 + 7; }
                }""" ]
                let g = List.exactlyOne r.RepeatedBodies
                Check.equal (g.Match, g.Definitions |> List.map _.Name) (QualifiersDiffer, [ "P.A"; "P.B"; "P.C" ]) ""
                Check.equal (r.Summary.RepeatedBodies, r.Summary.QualifiersDifferBodies, r.Summary.FieldRenamedBodies) (0, 1, 0) ""
                Check.stringContains (Report.render r 10) "| Qualifiers differ |" ""
                Check.stringContains (Report.render r 10) "Qualifier-differing body groups | 1" ""
                Check.stringContains (Html.render r 10) "Qualifiers differ" ""
                use doc = JsonDocument.Parse (Json.render r)
                Check.equal (doc.RootElement.GetProperty("repeated_bodies").[0].GetProperty("match").GetString ()) "qualifiers_differ" ""
                Check.equal (doc.RootElement.GetProperty("summary").GetProperty("qualifiers_differ_bodies").GetInt32 ()) 1 ""
            }
            test "the same field name with and without a qualifier matches across types" {
                let r = analyze [ "AB.cs", """class A { int x; int Get() { return this.x * 3 + 7; } }
                    class B { int x; int Get() { return x * 3 + 7; } }""" ]
                let g = List.exactlyOne r.RepeatedBodies
                Check.equal (g.Match, g.Definitions |> List.map _.Name) (QualifiersDiffer, [ "A.Get"; "B.Get" ]) ""
            }
            test "a member named like a parameter is not the parameter" {
                let r = analyze [ "Store.cs", """class Store {
                    IStore a, b;
                    void A(IStore a) { this.a = a; this.Log(a); }
                    void B(IStore b) { this.b = b; this.Log(b); }
                }""" ]
                let g = List.exactlyOne r.RepeatedBodies
                Check.equal g.Match FieldsRenamed "no exact copy"
                Check.equal g.TokenCount 11 "field and parameter get independent slots"
            }
            test "an initializer's members, named arguments and types are not fields" {
                let r = analyze [ "Reading.cs", """class Reading {
                    int Low { get; set; }
                    int High { get; set; }
                    Color Color;
                    Shade Shade;
                    Reading A() { return new Reading { Low = 1, Kind = 2 }; }
                    Reading B() { return new Reading { High = 1, Kind = 2 }; }
                    void C() { Make(Low: 1, Kind: 2); }
                    void D() { Make(High: 1, Kind: 2); }
                    void E() { Color c = Pick(); Use(c); }
                    void F() { Shade c = Pick(); Use(c); }
                }""" ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "a VB initializer's members and named arguments are not fields" {
                let source = """Class Reading
    Property Low As Integer
    Property High As Integer
    Function A() As Reading
        Return New Reading With {.Low = 1, .Kind = 2}
    End Function
    Function B() As Reading
        Return New Reading With {.High = 1, .Kind = 2}
    End Function
    Sub C()
        Make(Low:=1, Kind:=2)
    End Sub
    Sub D()
        Make(High:=1, Kind:=2)
    End Sub
End Class"""
                let r = analyze [ "Reading.vb", source ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "F# record labels and named arguments are not fields" {
                let source = """module M
type Store(low: int, high: int) =
    member _.A() = { low = 1; kind = 2 }
    member _.B() = { high = 1; kind = 2 }
    member _.C() = make(low = 1, kind = 2)
    member _.D() = make(high = 1, kind = 2)
"""
                let r = analyze [ "Store.fs", source ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "MyClass and an F# constructor's self identifier qualify fields" {
                let vbSource = """Class Store
    Private first, second As IStore
    Sub A(key As Integer)
        MyClass.first.Save(key)
    End Sub
    Sub B(key As Integer)
        second.Save(key)
    End Sub
End Class"""
                let vb = analyze [ "Store.vb", vbSource ]
                Check.equal (List.exactlyOne vb.RepeatedBodies).Match FieldsRenamed "VB"
                let fsSource = """module M
type Store(first: IStore) as self =
    member val Second = first
    member _.A(key) = self.Second.Save(key)
    member _.B(key) = first.Save(key)
"""
                let fs = analyze [ "Store.fs", fsSource ]
                Check.equal (List.exactlyOne fs.RepeatedBodies).Match FieldsRenamed "F#"
            }
            test "a self qualifier is marked, apart from the field it qualifies" {
                let f = Core.analyzeSource "Store.cs" "class Store { int x; int Run() { Log(); return this.x; } }"
                let roles = f.Functions.Head.BodyTokens |> Array.map (fun t -> t.Text, t.Role) |> List.ofArray
                Check.equal (List.skip 4 roles) [ "return", BodyRole.Other; "this", BodyRole.SelfQualifier; ".", BodyRole.Other; "x", BodyRole.Field; ";", BodyRole.Other ] ""
            }
            test "swapped fields stay apart within a type, and rename across types" {
                let r = analyze [ "Span.cs", """class Span {
                    double _low, _high, _target;
                    double A() { return _high - _low + _target * 2; }
                    double B() { return _low - _high + _target * 2; }
                    double C() { return _target - _low + _high * 2; }
                }
                class Other {
                    double _min, _max, _goal;
                    double D() { return _max - _min + _goal * 2; }
                }""" ]
                let g = List.exactlyOne r.RepeatedBodies
                Check.equal (g.Match, g.Definitions |> List.map _.Name) (FieldsRenamed, [ "Span.A"; "Other.D" ]) ""
                let shifted = analyze [ "Shift.cs", """class Shift {
                    int _a, _b, _c;
                    int A() { return _a + _b * 2; }
                    int B() { return _b + _c * 2; }
                }""" ]
                Check.isEmpty shifted.RepeatedBodies "a field in another slot"
                let disjoint = analyze [ "Pair.cs", """class Pair {
                    int _a, _b, _c, _d;
                    int A() { return _a + _b * 2; }
                    int B() { return _c + _d * 2; }
                }""" ]
                Check.equal (List.exactlyOne disjoint.RepeatedBodies).Match FieldsRenamed "other fields"
            }
            test "local functions of one type that swap its fields stay apart" {
                let cs = analyze [ "Budget.cs", """class Budget {
                    int income, costs;
                    int Profit() { int Net() => income - costs; return Net() + 1; }
                    int Loss() { int Deficit() => costs - income; return Deficit() + 2; }
                }""" ]
                Check.isEmpty cs.RepeatedBodies "C#"
                let fs = analyze [ "Budget.fs", "module M\ntype Budget(income: int, costs: int) =\n    member _.Profit () =\n        let net x = income - costs * x\n        net 1 + net 3\n    member _.Loss () =\n        let deficit x = costs - income * x\n        deficit 5 * deficit 2\n" ]
                Check.isEmpty fs.RepeatedBodies "F#"
            }
            test "local functions of one type that use other fields are renamed" {
                let r = analyze [ "Pair.cs", """class Pair {
                    int a, b, c, d;
                    int A() { int First() => a - b; return First() + 1; }
                    int B() { int Second() => c - d; return Second() + 2; }
                }""" ]
                let g = List.exactlyOne r.RepeatedBodies
                Check.equal (g.Match, g.Definitions |> List.map _.Name) (FieldsRenamed, [ "Pair.A.First"; "Pair.B.Second" ]) ""
            }
            test "types that share only their name are different types" {
                let margin = "int low, high; int Margin() => high - low;"
                let spread = "int low, high; int Spread() => low - high;"
                let vb name body = $"Class {name}\n    Dim low, high As Integer\n    Function Gap() As Integer\n        Return {body}\n    End Function\nEnd Class\n"
                let fs name body = $"type {name}(low: int, high: int) =\n    member _.Gap () = {body}\n"
                for what, path, source in
                    [ "C# namespaces", "A.cs", $"namespace North {{ class Limits {{ {margin} }} }}\nnamespace South {{ class Limits {{ {spread} }} }}"
                      "C# type parameters", "A.cs", $"class Limits {{ {margin} }}\nclass Limits<T> {{ {spread} }}"
                      "VB namespaces", "A.vb", "Namespace North\n" + vb "Limits" "high - low" + "End Namespace\nNamespace South\n" + vb "Limits" "low - high" + "End Namespace\n"
                      "F# namespaces", "A.fs", "namespace North\n" + fs "Limits" "high - low" + "namespace South\n" + fs "Limits" "low - high"
                      "F# type parameters", "A.fs", "module M\n" + fs "Limits" "high - low" + fs "Limits<'a>" "low - high" ] do
                    Check.equal (analyze [ path, source ]).RepeatedBodies.Length 1 what
            }
            test "parts of one type in one namespace written twice are one type" {
                let part body = $"namespace N {{ partial class Limits {{ {body} }} }}\n"
                let r = analyze [ "A.cs", part "int low, high; int Margin() => high - low;" + part "int low, high; int Spread() => low - high;" ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "a field that names a member of an anonymous object is not renamed" {
                let cs before after = $"class Audit {{ int Price, Tax; object Before() => {before}; object After() => {after}; }}"
                let vb before after = $"Class Audit\n    Dim Price, Tax As Integer\n    Function Before() As Object\n        Return {before}\n    End Function\n    Function After() As Object\n        Return {after}\n    End Function\nEnd Class\n"
                for path, source in
                    [ "A.cs", cs "new { Price }" "new { Tax }"
                      "A.cs", cs "new { this.Price }" "new { this.Tax }"
                      "A.vb", vb "New With {Price}" "New With {Tax}"
                      "A.vb", vb "New With {Key Me.Price}" "New With {Key Me.Tax}" ] do
                    Check.isEmpty (analyze [ path, source ]).RepeatedBodies source
                for path, source in
                    [ "A.cs", cs "new { Sum = Price }" "new { Sum = Tax }"
                      "A.vb", vb "New With {.Sum = Price}" "New With {.Sum = Tax}" ] do
                    Check.equal (List.exactlyOne (analyze [ path, source ]).RepeatedBodies).Match FieldsRenamed source
            }
            test "an escaped field is the field, though no exact copy of it" {
                let r = analyze [ "Invoice.cs", "class Invoice { int total, fee; int Amount() => this.total + fee; int Due() => @total + fee; }" ]
                Check.equal (List.exactlyOne r.RepeatedBodies).Match QualifiersDiffer "C# field"
                let declared = analyze [ "Invoice.cs", "class Invoice { int @total, fee; int Amount(int x) => total * x + fee; int Due(int y) => @total * y + fee; }" ]
                Check.equal (List.exactlyOne declared.RepeatedBodies).Match QualifiersDiffer "C# declarations"
                let keyword = analyze [ "Invoice.cs", "class Invoice { int @class, fee; int Amount() => @class + fee; int Due() => this.@class + fee; }" ]
                Check.equal (List.exactlyOne keyword.RepeatedBodies).Match QualifiersDiffer "C# keyword"
                let fs = analyze [ "Invoice.fs", "module M\ntype Invoice(total: int, fee: int) =\n    member _.Amount () = total * 3 + fee\n    member _.Due () = ``total`` * 3 + fee\n" ]
                Check.equal (List.exactlyOne fs.RepeatedBodies).Match QualifiersDiffer "F#"
            }
            test "one type's parts are one, however their names and namespaces are written" {
                let part name body = $"partial class {name} {{ {body} }}\n"
                let first = "int low, high; int A(int k) => Math.Max(high - low, k);"
                let second = "int B(int k) => Math.Max(low - high, k);"
                for what, source in
                    [ "escaped", part "@Limits" first + part "Limits" second
                      "spaced", "namespace A . B { " + part "Limits" first + " }\nnamespace A.B { " + part "Limits" second + " }"
                      "nested", "namespace A { namespace B { " + part "Limits" first + " } }\nnamespace A.B { " + part "Limits" second + " }"
                      "in a partial type", part "Outer" (part "Limits" first) + part "Outer" (part "Limits" second) ] do
                    Check.isEmpty (analyze [ "A.cs", source ]).RepeatedBodies what
                    let elsewhere = source + "class Other { int min, max; int C(int k) => Math.Max(min - max, k); }"
                    Check.equal (List.exactlyOne (analyze [ "A.cs", elsewhere ]).RepeatedBodies).Match FieldsRenamed $"{what}: another type"
                let vb name body = $"Namespace N\nPartial Class {name}\n{body}End Class\nEnd Namespace\n"
                let r = analyze [ "A.vb", vb "Port" "Dim first As Object\n" + vb "[Port]" "Sub A(n As Integer)\nfirst.Send(n + 1)\nEnd Sub\n" + vb "Other" "Dim last As Object\n" + vb "other" "Sub B(n As Integer)\nlast.Send(n + 1)\nEnd Sub\n" ]
                Check.equal (List.exactlyOne r.RepeatedBodies).Match FieldsRenamed "VB"
            }
            test "copies with the same calls do not hide a body with others, whatever the order" {
                let method (name, body, call) = $"int {name}(int k) {{ Check(k); Log(k); return Math.{call}({body}, k) * 2; }}"
                let x, y = method ("X", "high - low", "Max"), method ("Y", "low - high", "Max")
                let a ms = "class A { int high, low; " + String.concat " " ms + " }"
                let b = "class B { int high, low; " + method ("Z", "high - low", "Max") + " }"
                let c = "class C { int high, low; " + method ("W", "high - low", "Min") + " }"
                for types in [ [ a [ x; y ]; b; c ]; [ a [ y; x ]; b; c ]; [ c; b; a [ y; x ] ] ] do
                    let g = List.exactlyOne (analyze [ "A.cs", String.concat "\n" types ]).ParameterizedBodies
                    Check.isTrue (g.Instances |> List.exists (fun i -> i.Definition.Name = "C.W")) (String.concat " " types)
            }
            test "a VB parameter written [Me] is not the instance" {
                let store = "Class Store\nDim First, Second As Object\n"
                let body name self field = $"Sub {name}([Me] As Other, key As Integer)\n{self}.{field}.Save(key + 1)\nEnd Sub\n"
                Check.isEmpty (analyze [ "A.vb", store + body "A" "[Me]" "First" + body "B" "[Me]" "Second" + "End Class" ]).RepeatedBodies "parameter"
                Check.equal (List.exactlyOne (analyze [ "A.vb", store + body "A" "Me" "First" + body "B" "Me" "Second" + "End Class" ]).RepeatedBodies).Match FieldsRenamed "instance"
            }
            test "a setter's value and the result a VB getter assigns are not fields" {
                let cs = Core.analyzeSource "A.cs" "class A { int value; int Low { get { return value + 1; } set { this.value = value + 1; } } }"
                Check.equal (cs.Functions.Head.BodyTokens |> Array.filter (fun t -> t.Text = "value") |> Array.map _.Role) [| BodyRole.Field; BodyRole.Field; BodyRole.Other |] "C#"
                let vb = Core.analyzeSource "A.vb" "Class A\nReadOnly Property Low As Integer\nGet\nLow = 1 + 2\nEnd Get\nEnd Property\nFunction B() As Integer\nReturn Low + 2\nEnd Function\nEnd Class"
                Check.equal [ for f in vb.Functions -> f.BodyTokens |> Array.exists (fun t -> t.Role = BodyRole.Field) ] [ false; true ] "VB"
            }
            test "an F# type is not the field it shares its name with" {
                let source low high = $"module M\ntype low = int\ntype high = string\ntype P (low: int, high: int) =\n    member _.A (x: obj) = {low}\n    member _.B (x: obj) = {high}\n"
                for call in [ (fun name -> $"printfn \"%%A\" (unbox<{name}> x)"); (fun name -> $"printfn \"%%A\" (x :?> {name})"); (fun name -> $"printfn \"%%A\" (unbox<list<{name}>> x)") ] do
                    Check.isEmpty (analyze [ "M.fs", source (call "low") (call "high") ]).RepeatedBodies (call "low")
            }
            test "an F# name in double backticks is no literal and no numbered local" {
                let pair a b = $"module M\nlet ``true`` = 3\nlet ``$0`` = 4\nlet a (x: int) = printfn \"%%A\" (x, {a})\nlet b (x: int) = printfn \"%%A\" (x, {b})\n"
                Check.isEmpty (analyze [ "M.fs", pair "``true``" "true" ]).RepeatedBodies "literal"
                Check.isEmpty (analyze [ "M.fs", pair "``$0``" "x" ]).RepeatedBodies "local"
            }
            test "a VB comparison of one name is no reset" {
                let two (body: string -> string) = (analyze [ "A.vb", "Class S\nPrivate Low, High As Integer\n" + body "Low" + body "High" + "End Class\n" ]).RepeatedBodies |> List.map _.Match
                for what, body in
                    [ "Return", (fun f -> $"Function A{f}() As Boolean\nReturn {f} = 0\nEnd Function\n")
                      "Return, parenthesized", (fun f -> $"Function A{f}() As Boolean\nReturn (Me.{f} = 0)\nEnd Function\n")
                      "If", (fun f -> $"Function A{f}() As Boolean\nIf {f} = 0 Then Return True\nReturn False\nEnd Function\n")
                      "Case", (fun f -> $"Function A{f}(n As Integer) As Boolean\nSelect Case n\nCase = {f}\nReturn True\nEnd Select\nReturn False\nEnd Function\n")
                      "an assigned comparison", (fun f -> $"Sub A{f}(ByRef same As Boolean)\nsame = {f} = 0\nEnd Sub\n") ] do
                    Check.equal (two body) [ FieldsRenamed ] what
                for what, body in
                    [ "reset", (fun f -> $"Sub A{f}()\n{f} = 0\nEnd Sub\n")
                      "qualified reset", (fun f -> $"Sub A{f}()\nMe.{f} = 0\nEnd Sub\n")
                      "getter", (fun f -> $"Function A{f}() As Integer\nReturn {f}\nEnd Function\n") ] do
                    Check.isEmpty (two body) what
            }
            test "an F# getter or reset of a name in double backticks is trivial" {
                let groups body =
                    (analyze [ "M.fs", "module M\ntype T () =\n    let mutable ``a b`` = 1\n    let mutable ``c d`` = 1\n    member _.A () = " + body "``a b``" + "\n    member _.B () = " + body "``c d``" + "\n" ]).RepeatedBodies
                    |> List.map _.Match
                Check.isEmpty (groups id) "getter"
                Check.isEmpty (groups (fun f -> $"{f} <- 0")) "reset"
                Check.equal (groups (fun f -> $"{f} + 1")) [ FieldsRenamed ] "more than a getter"
            }
            test "names of an F# let rec hide fields in every binding" {
                let two f g = $"module M\ntype T (port: int, spare: int) =\n    member _.A (n: int) =\n        let rec go k = {f} (k - 1) + 1\n        and port k = go k\n        go n\n    member _.B (n: int) =\n        let rec go k = {g} (k - 1) + 1\n        and spare k = go k\n        go n\n"
                Check.isEmpty ((analyze [ "M.fs", two "port" "spare" ]).RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed)) "hidden"
                let after (name: string) = $"    member _.{name} (n: int) =\n        let k = (let rec go k = go (k - 1) in go n)\n        k + {name.ToLower ()}\n"
                Check.equal ((analyze [ "M.fs", "module M\ntype T (port: int, spare: int) =\n" + after "Port" + after "Spare" ]).RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed)).Length 1 "after them"
            }
            test "an F# comparison of one name is no reset" {
                let source name op = $"type {name} () =\n    member val Low = 1 with get, set\n    member self.Run{name} (limit: int) = self.Low {op} limit\n"
                let groups op = (analyze [ "M.fs", "module M\n" + source "P" op + source "Q" op ]).RepeatedBodies
                Check.equal (List.exactlyOne (groups "=")).Match Exact "comparison"
                Check.isEmpty (groups "<-") "reset"
            }
            test "a name that belongs to a type, a query or another object is no field" {
                let cs body = "class Order { public class Line { public int N; } } class Invoice { public class Line { public int N; } }\nclass Store { Order Order { get; set; } Invoice Invoice { get; set; } string Home { get; set; } string Work { get; set; } int[] port, spare;\n" + body + "\n}"
                let vb body = "Class Order\nPublic Class Line\nEnd Class\nEnd Class\nClass Invoice\nPublic Class Line\nEnd Class\nEnd Class\nClass Store\nProperty Order As Order\nProperty Invoice As Invoice\nPrivate port, spare As Integer()\n" + body + "\nEnd Class"
                let vbQuery name rest = $"Function {name}(xs As List(Of Order)) As Object\nReturn From x In xs {rest}\nEnd Function\n"
                let fs body = "module M\ntype Store (port: int list, spare: int list) =\n    member _.Width = 1\n    member _.Height = 2\n" + body
                let fsQuery name rest = $"    member _.{name} (xs: int list, ys: int list) =\n        query {{ for x in xs do\n                {rest} }}\n"
                for what, path, source in
                    [ "C# qualified type", "A.cs", cs "object A(int n) { return new Order.Line { N = n }; } object B(int n) { return new Invoice.Line { N = n }; }"
                      "C# type test", "A.cs", cs "bool A(object o) => o is Order.Line l && l.N > 1; bool B(object o) => o is Invoice.Line l && l.N > 1;"
                      "C# property pattern", "A.cs", cs "bool A(Store other) => other is { Home.Length: > 3 }; bool B(Store other) => other is { Work.Length: > 3 };"
                      "C# join into", "A.cs", cs "object A(int[] xs, int[] ys) => from x in xs join y in ys on x equals y into port select port.Count() + x; object B(int[] xs, int[] ys) => from x in xs join y in ys on x equals y into port select spare.Count() + x;"
                      "VB qualified type", "A.vb", vb "Function A(n As Integer) As Object\nReturn New Order.Line(n + 1)\nEnd Function\nFunction B(n As Integer) As Object\nReturn New Invoice.Line(n + 1)\nEnd Function"
                      "VB group into", "A.vb", vb (vbQuery "A" "Group By k = x.Id Into port = Group Select port.Count()" + vbQuery "B" "Group By k = x.Id Into port = Group Select spare.Count()")
                      "VB select", "A.vb", vb (vbQuery "A" "Select x.Port Where Port > 1" + vbQuery "B" "Select x.Port Where spare > 1")
                      "VB anonymous select", "A.vb", vb (vbQuery "A" "Select x, port Where x.Id > 1" + vbQuery "B" "Select x, spare Where x.Id > 1")
                      "F# shorthand lambda", "A.fs", fs "    member _.A (xs: Store list) = xs |> List.map _.Width\n    member _.B (xs: Store list) = xs |> List.map _.Height\n"
                      "F# join", "A.fs", fs (fsQuery "A" "join port in ys on (x = port)\n                select (port * x)" + fsQuery "B" "join spare in ys on (x = spare)\n                select (spare * x)")
                      "F# groupJoin into", "A.fs", fs (fsQuery "A" "groupJoin y in ys on (x = y) into port\n                select (port, x)" + fsQuery "B" "groupJoin y in ys on (x = y) into port\n                select (spare, x)") ] do
                    Check.isEmpty ((analyze [ path, source ]).RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed)) what
            }
            test "an abstract F# property and a type's fields in its extension are fields" {
                let two receiver = $"    member this.Wide (n: int) = {receiver}Width * n + 1\n    member this.High (n: int) = {receiver}Height * n + 1\n"
                for what, source in
                    [ "abstract", "module M\n[<AbstractClass>]\ntype Shape () =\n    abstract Width: int\n    abstract Height: int\n" + two "this."
                      "extension", "module M\ntype Size = { Width: int; Height: int }\ntype Size with\n" + two "this." ] do
                    Check.equal (List.exactlyOne (analyze [ "M.fs", source ]).RepeatedBodies).Match FieldsRenamed what
                Check.isEmpty (analyze [ "M.fs", "module M\n[<AbstractClass>]\ntype Shape () =\n    abstract Width: int -> int\n    abstract Height: int -> int\n    member this.A (n: int) = this.Width n + 1\n    member this.B (n: int) = this.Height n + 1\n" ]).RepeatedBodies "a method is none"
            }
            test "an F# type's extension doesn't see its constructor's parameters" {
                let source = "module M\nlet port = 3\nlet spare = 4\ntype Store (port: int, spare: int) =\n    member _.Sum = port + spare\ntype Store with\n    member _.A (n: int) = port * n\n    member _.B (n: int) = spare * n\n"
                Check.isEmpty (analyze [ "M.fs", source ]).RepeatedBodies ""
            }
            test "an abstract F# method with a constraint is no property" {
                let source = "module M\n[<AbstractClass>]\ntype T () =\n    abstract Same: 'a -> bool when 'a: equality\n    abstract Other: 'a -> bool when 'a: equality\n    member this.A (n: int) = if this.Same n then 1 else 0\n    member this.B (n: int) = if this.Other n then 1 else 0\n"
                Check.isEmpty (analyze [ "M.fs", source ]).RepeatedBodies ""
            }
            test "an F# lambda's parameter hides the self identifier of a member that is all lambda" {
                let source = "module M\ntype T () =\n    member val X = 1 with get, set\n    member val Y = 1 with get, set\n" + String.concat "" [ for i in 0 .. 19 -> $"    member this.F{i} (n: int) = fun (this: T) -> this.X * n + {i}\n    member this.G{i} (n: int) = fun (this: T) -> this.Y * n + {i}\n" ]
                Check.isEmpty (analyze [ "M.fs", source ]).RepeatedBodies ""
            }
            test "an F# query's names are its own, and a join's source reads fields" {
                let store body = "module M\ntype Store (port: int list, spare: int list) =\n" + body
                let nested name last = $"    member _.{name} (xs: int seq, ys: int seq) =\n        query {{ for x in xs do\n                where (query {{ for y in ys do\n                               join port in ys on (y = port)\n                               exists (port = x) }})\n                select (x, {last}) }}\n"
                let joined name source = $"    member _.{name} (xs: int seq) =\n        query {{ for x in xs do\n                join port in {source} on (x = port)\n                select (x * port) }}\n"
                for source in [ store (nested "A" "port" + nested "B" "spare"); store (joined "A" "port" + joined "B" "spare") ] do
                    Check.equal (List.exactlyOne (analyze [ "M.fs", source ]).RepeatedBodies).Match FieldsRenamed source
            }
            test "a capitalized F# parameter hides a field" {
                Check.isEmpty (analyze [ "M.fs", "module M\ntype T (Port: int, Spare: int) =\n    member _.A (Port: int) = Port * 3 + 1\n    member _.B (n: int) = Spare * 3 + 1\n" ]).RepeatedBodies ""
            }
            test "an F# groupJoin's name is seen in its own condition" {
                let joined kind name source other = $"    member _.{name} (xs: int list, ys: int list) =\n        query {{ for x in xs do\n                {kind} port in {source} on (x = {other}) into g\n                select (x, g) }}\n"
                for kind in [ "groupJoin"; "leftOuterJoin" ] do
                    let groups own bodies = (analyze [ "M.fs", $"module M\ntype T (port: {own}, spare: {own}) =\n" + bodies ]).RepeatedBodies
                    Check.isEmpty (groups "int" (joined kind "A" "ys" "port" + joined kind "B" "ys" "spare")) kind
                    Check.equal (List.exactlyOne (groups "int list" (joined kind "A" "port" "port" + joined kind "B" "spare" "port"))).Match FieldsRenamed $"{kind}, source"
            }
            test "a capitalized F# constructor parameter or let value is a field" {
                let two = "    member _.A (n: int) = Port * 3 + 1\n    member _.B (n: int) = Spare * 3 + 1\n"
                for start in [ "type T (Port: int, Spare: int) =\n"; "type T () =\n    let Port, Spare = 1, 2\n"; "type T () =\n    let (Port, Spare) = 1, 2\n" ] do
                    Check.equal (List.exactlyOne (analyze [ "M.fs", "module M\n" + start + two ]).RepeatedBodies).Match FieldsRenamed start
            }
            test "a C# type that starts a constant's path is no field" {
                let two (body: string) = "class Order { public const int Line = 1; } class Invoice { public const int Line = 2; }\nclass Store { Order Order { get; set; } Invoice Invoice { get; set; } const int Low = 1, High = 2;\n" + body + "\n}"
                let both (a: string) b (body: string) = two ("int A(object o, int n) { " + body.Replace ("@", a) + " } int B(object o, int n) { " + body.Replace ("@", b) + " }")
                for body in [ "return o is not @ && o != null ? 1 : 0;"; "switch (o) { case @: return n + 1; default: return 2; }"; "return o switch { @ => n + 1, _ => 2 };"; "return o is @ or null ? 1 : 0;"; "return o is > @ ? 1 : 0;"; "return o is (@ + 1) ? 1 : 0;" ] do
                    Check.isEmpty (analyze [ "A.cs", both "Order.Line" "Invoice.Line" body ]).RepeatedBodies body
                    Check.equal ((analyze [ "A.cs", both "Low" "High" body ]).RepeatedBodies |> List.map _.Match) [ FieldsRenamed ] $"a constant of the type: {body}"
            }
            test "a C# extension block's members see the fields of the type around it" {
                let source = "static class Ext { static int[] names, codes; extension(int s) { int Name(int n) => names[s] + n; int Code(int n) => codes[s] + n; } }"
                Check.equal (List.exactlyOne (analyze [ "A.cs", source ]).RepeatedBodies).Match FieldsRenamed ""
                let hidden = "static class Ext { static int s, t; extension(int s) { int Name(int n) => s * 2 + n; int Code(int n) => t * 2 + n; } }"
                Check.isEmpty (analyze [ "A.cs", hidden ]).RepeatedBodies "the receiver is no field"
            }
            test "bodies that differ only in a lambda parameter named like a field are exact copies" {
                let r = analyze [ "A.cs", "class A { int x; int F(int[] ys) => x + ys.Sum(x => x * 2); int G(int[] ys) => x + ys.Sum(z => z * 2); }" ]
                Check.equal (List.exactlyOne r.RepeatedBodies).Match Exact ""
                Check.equal r.Summary.RepeatedBodies 1 ""
            }
            test "fields that lambda parameters are named like keep their names in an exact copy" {
                let kinds f g = (analyze [ "A.cs", $"class S {{ int x, z; int F(int[] ys) => {f}; int G(int[] ys) => {g}; }}" ]).RepeatedBodies |> List.map _.Match
                Check.equal (kinds "x + ys.Sum(x => x * 2)" "z + ys.Sum(z => z * 2)") [ FieldsRenamed ] "renamed"
                Check.isEmpty (kinds "(x - z) + ys.Sum(x => x * 2) + ys.Sum(z => z * 3)" "(z - x) + ys.Sum(z => z * 2) + ys.Sum(x => x * 3)") "swapped"
                Check.equal (kinds "ys.Sum(x => x * 2) + 1" "ys.Sum(z => z * 2) + 1") [ Exact ] "locals only"
            }
            test "a copy whose field is inherited or in another file stays exact beside a lambda parameter of its name" {
                let run name k = $"int {name}(int[] ys, int {k}) => x + ys.Sum(x => x * {k});"
                let names files = (analyze files).RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name |> List.sort)
                Check.equal (names [ "A.cs", "class S { int x; " + run "F" "k" + " } class T : Base { " + run "G" "j" + " }" ]) [ Exact, [ "S.F"; "T.G" ] ] "inherited"
                Check.equal (names [ "P1.cs", "partial class P { int x; " + run "F" "k" + " }"; "P2.cs", "partial class P { " + run "G" "k" + run "H" "k" + " }" ]) [ Exact, [ "P.F"; "P.G"; "P.H" ] ] "another file"
                let fs = "module M =\n    let name = Some \"a\"\n    let get () = match name with Some name -> name.Length + 77 | None -> 0\ntype U (name: string option) =\n    member _.Get () = match name with Some name -> name.Length + 77 | None -> 0\n"
                Check.equal (names [ "M.fs", fs ] |> List.map fst) [ Exact ] "F# module value"
                let parameters = "class S { int x; " + "int I(int[] ys) => x + ys.Sum(x => x * 2); } class T { int G(int[] ys, int a) => a + ys.Sum(a => a * 2); int H(int[] ys, int b) => b + ys.Sum(b => b * 2); }"
                Check.equal (names [ "A.cs", parameters ]) [ Exact, [ "T.G"; "T.H" ] ] "parameters"
            }
            test "a name is a field or a parameter by where it is bound, not by its other uses" {
                let names path source = (analyze [ path, source ]).RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name |> List.sort)
                let get (name: string) = $"match {name} with Some {name} -> {name}.Length + 77 | None -> 0"
                let name, other = get "name", get "other"
                let fs = $"module M =\n    let get (name: string option) = {name}\n    let put (other: string option) = {other}\ntype U (name: string option) =\n    member _.Get () = {name}\n"
                Check.equal (names "M.fs" fs) [ Exact, [ "M.M.get"; "M.M.put" ] ] "F#"
                let sum name parameter = $"int {name}(int[] ys, int {parameter}) => {parameter} + ys.Sum({parameter} => {parameter} * 2);"
                Check.equal (names "A.cs" ("class S { int x; int F(int[] ys) => x + ys.Sum(x => x * 2); } class T { " + sum "G" "x" + sum "H" "z" + " }")) [ Exact, [ "T.G"; "T.H" ] ] "C#"
                let vb name parameter = $"Function {name}(ys As Integer(), {parameter} As Integer) As Integer\nReturn {parameter} * 3 + ys.Length\nEnd Function\n"
                Check.equal (names "A.vb" ("Class S\nPrivate x As Integer\nFunction F(ys As Integer()) As Integer\nReturn x * 3 + ys.Length\nEnd Function\nEnd Class\nClass T\n" + vb "G" "x" + vb "H" "z" + "End Class")) [ Exact, [ "T.G"; "T.H" ] ] "VB"
            }
            test "a local stays one beside a lambda parameter of its name, however it is declared" {
                let cs body = "A.cs", (fun x -> $"int {x}F(int[] xs, int n) {{ {(body: string -> string) x} }}"), (fun (ms: string) -> "class S { " + ms + " }")
                let vb body = "A.vb", (fun x -> $"Function {x}F(xs As Integer(), n As Integer) As Integer\n{(body: string -> string) x}\nEnd Function\n"), (fun (ms: string) -> "Class S\n" + ms + "End Class")
                let vbLambda x = $"Foo(xs.Select(Function({x}) {x} + 1))\n"
                for path, method, wrap in
                    [ cs (fun x -> $"G(xs.Select({x} => {x} + 1)); return H(from a in xs join z in xs on a equals z into {x} select a + {x}.Count());")
                      cs (fun x -> $"int {x} = n; return g(); int g() {{ return {x} + xs.Sum({x} => {x} * 9105); }}")
                      vb (fun x -> vbLambda x + $"Return Bar(From a In xs Group Join z In xs On a Equals z Into {x} = Group Select a + {x}.Count())")
                      vb (fun x -> vbLambda x + $"For [{x}] = 1 To 2\nFoo({x} + 1)\nNext\nReturn 1")
                      vb (fun x -> vbLambda x + $"For Each {x} In xs\nFoo({x} + 1)\nNext\nReturn 1")
                      vb (fun x -> vbLambda x + $"Try\nFoo(1)\nCatch {x} As Exception\nFoo({x})\nEnd Try\nReturn 1") ] do
                    let r = analyze [ path, wrap (method "low" + method "high") ]
                    Check.isNonEmpty r.RepeatedBodies (method "low")
                    Check.isEmpty (r.RepeatedBodies |> List.filter (fun g -> g.Match <> Exact)) (method "low")
            }
            test "a VB With reads the local, not a field of its name" {
                let run name (local: string) = $"Function {name}(s As String) As Integer\nDim {local} = s\nWith {local}\nReturn .Length + 1\nEnd With\nEnd Function\n"
                let r = analyze [ "A.vb", "Class D\nPrivate low, high As Integer\n" + run "A" "low" + run "B" "high" + "End Class" ]
                Check.equal (r.RepeatedBodies |> List.map _.Match) [ Exact ] ""
            }
            test "an F# self identifier is itself whether or not it reads a field" {
                let kinds body = (analyze [ "M.fs", "module M\ntype T (port: int) =\n    member val Size = 1 with get, set\n    member this.Run (n: int) = n + 1\n" + body ]).RepeatedBodies |> List.map _.Match
                Check.equal (kinds "    member this.A (n: int) = this.Size * 2 + this.Run n\n    member this.B (n: int) = port * 2 + this.Run n\n") [ FieldsRenamed ] "a method of its own"
                Check.equal (kinds "    member this.A (f: (int -> int) -> int) = this.Size + f (fun this -> this * 7)\n    member this.B (f: (int -> int) -> int) = this.Size + f (fun a -> a * 7)\n") [ Exact ] "a lambda's parameter of its name"
            }
            test "names F# computation expressions, patterns and loops bind are locals" {
                let kinds body = (analyze [ "M.fs", "module M\nlet f run = " + body "one" + "\nlet g run = " + body "two" + "\n" ]).RepeatedBodies |> List.map _.Match
                for body in
                    [ fun x -> $"async {{ let! {x} = run 1\n                    return {x} + 1 }}"
                      fun x -> $"async {{ use! {x} = run 1\n                    return {x} + 1 }}"
                      fun x -> $"async {{ let! {x} = run 1\n                    and! k = run 2\n                    return {x} + k }}"
                      fun x -> $"async {{ match! run 1 with {x} -> return {x} + 1 }}"
                      fun x -> $"[ for {x} in run 1 do yield {x} + 1 ]"
                      fun x -> $"for {x} in 1 .. 9 do run ({x} + 1)"
                      fun x -> $"for {x} = 1 to 9 do run ({x} + 1)"
                      fun x -> $"run 1 |> Seq.map (function Some {x} -> {x} + 1 | None -> 0)"
                      fun x -> $"try run 1 with {x} -> raise (exn (\"\", {x}))"
                      fun x -> $"query {{ for {x} in run 1 do\n                    where ({x} > 1)\n                    select ({x} + 1) }}"
                      fun x -> $"let inline {x} k = k + 1 in {x} (run 1)"
                      fun x -> $"let ({x}, _) as k = run 1 in {x} + fst k" ] do
                    Check.equal (kinds body) [ Exact ] (body "x")
            }
            test "an F# member passing on itself is no copy of one passing on a parameter" {
                let kinds self a b = (analyze [ "M.fs", $"module M\ntype T () =\n    member val X = 1 with get, set\n    member this.A (g: T -> int, o: T) = this.X * 3 + g {a}\n    member {self}.B (g: T -> int, o: T) = {self}.X * 3 + g {b}\n" ]).RepeatedBodies |> List.map _.Match
                Check.isEmpty (kinds "this" "this" "o") "itself and a parameter"
                Check.equal (kinds "self" "this" "self") [ Exact ] "itself, under another name"
            }
            test "an F# join's name is seen in the right key alone, and after a plain join" {
                let two kind left right last into =
                    let run name field = $"    member _.{name} (xs: int list, ys: int list) =\n        query {{ for x in xs do\n                {kind} port in ys on (x + {left field} = {right field}){into}\n                select (x, {last field}) }}\n"
                    (analyze [ "M.fs", "module M\ntype T (port: int, spare: int) =\n" + run "A" "port" + run "B" "spare" ]).RepeatedBodies |> List.map _.Match
                let field, fixedName = id, (fun (_: string) -> "1")
                for kind, into in [ "join", ""; "groupJoin", " into g"; "leftOuterJoin", " into g" ] do
                    Check.equal (two kind field fixedName fixedName into) [ FieldsRenamed ] $"{kind}, left key"
                    Check.isEmpty (two kind fixedName field fixedName into) $"{kind}, right key"
                Check.isEmpty (two "join" fixedName fixedName field "") "after a join"
                for kind in [ "groupJoin"; "leftOuterJoin" ] do
                    Check.equal (two kind fixedName fixedName field " into g") [ FieldsRenamed ] $"after a {kind}"
            }
            test "an exact group is reported whichever copy comes first" {
                let own = "type A = { X: int } with member this.Get () = this.X\n"
                let inherited name = $"type {name} () =\n    inherit Base ()\n    member this.Get () = this.X\n"
                for types in [ [ own; inherited "B"; inherited "C" ]; [ inherited "B"; inherited "C"; own ] ] do
                    let g = List.exactlyOne (analyze [ "M.fs", "module M\n" + String.concat "" types ]).RepeatedBodies
                    Check.equal g.Definitions.Length 3 ""
            }
            test "exact copies do not hide a renamed match, whatever the order" {
                let method (name, body) = $"int {name}(int k) => Math.Max({body}, k);"
                let x, y = method ("X", "high - low"), method ("Y", "low - high")
                let a ms = "class A { int high, low; " + String.concat " " ms + " }"
                let b = "class B { int high, low; " + method ("Z", "high - low") + " }"
                for types in [ [ a [ x; y ]; b ]; [ a [ y; x ]; b ]; [ b; a [ x; y ] ]; [ b; a [ y; x ] ] ] do
                    let r = analyze [ "A.cs", String.concat "\n" types ]
                    let named kind = r.RepeatedBodies |> List.filter (fun g -> g.Match = kind) |> List.map (fun g -> g.Definitions |> List.map _.Name |> List.sort)
                    Check.equal (named FieldsRenamed) [ [ "A.Y"; "B.Z" ] ] (String.concat " " types)
                    Check.equal (named Exact) [ [ "A.X"; "B.Z" ] ] (String.concat " " types)
            }
            test "thousands of exact groups beside qualified ones report in near-linear time" {
                let body container line (texts: (string * BodyRole) list) : RepeatedBodies.Body =
                    { Place = place "A.cs" line line; Language = SourceLanguage.CSharp; Container = container; DeclaredIn = Map.empty; SelfQualifiers = set [ "this" ]
                      Tokens = [| for text, role in texts -> { Line = line; Text = text; Window = WindowKind.Content; Role = role } |]
                      Spellings = Map.empty }
                let count = 10000
                let bodies =
                    [ for i in 0 .. count - 1 do
                          let rest = [ "port", BodyRole.Field; ".", BodyRole.Other; $"Send{i}", BodyRole.Other; "(", BodyRole.Other; ")", BodyRole.Other ]
                          body "A" (3 * i + 1) rest
                          body "B" (3 * i + 2) rest
                          body "C" (3 * i + 3) ([ "this", BodyRole.SelfQualifier; ".", BodyRole.Other ] @ rest) ]
                let clock = System.Diagnostics.Stopwatch.StartNew ()
                let groups = (RepeatedBodies.find 1 bodies).Groups
                Check.equal (groups |> List.countBy _.Match) [ QualifiersDiffer, count ] ""
                Check.isTrue (clock.Elapsed.TotalSeconds < 5.0) $"{clock.Elapsed}"
            }
            test "thousands of copies that swap two fields report in near-linear time" {
                let body line first second : RepeatedBodies.Body =
                    { Place = place "A.cs" line line; Language = SourceLanguage.CSharp; Container = "A"; DeclaredIn = Map.empty; SelfQualifiers = set [ "this" ]
                      Tokens = [| for text, role in [ first, BodyRole.Field; "-", BodyRole.Other; second, BodyRole.Field ] -> { Line = line; Text = text; Window = WindowKind.Content; Role = role } |]
                      Spellings = Map.empty }
                let count = 10000
                let bodies = [ for i in 0 .. count - 1 do body (2 * i + 1) "low" "high"; body (2 * i + 2) "high" "low" ]
                let clock = System.Diagnostics.Stopwatch.StartNew ()
                let groups = (RepeatedBodies.find 1 bodies).Groups
                Check.equal (groups |> List.map (fun g -> g.Match, g.Definitions.Length)) [ Exact, count; Exact, count ] ""
                Check.isTrue (clock.Elapsed.TotalSeconds < 5.0) $"{clock.Elapsed}"
            }
            test "field matching leaves clone tokens as they were" {
                let copy name at last = $"class {name} {{ IStore service; void Run(int x) {{\n" + String.concat "" [ for i in 1 .. 12 -> $"{at}service.{at}Send{i}(x + {i});\n" ] + last + "} }\n"
                let clones other = (analyze [ "A.cs", copy "A" "" "" + copy "B" other "x++;\n" ]).Clones
                Check.isNonEmpty (clones "") "same spelling"
                Check.isEmpty (clones "@") "@Send is another token than Send, as clones read it"
            }
            test "field reuse and local reuse must both agree" {
                let r = analyze [ "Store.cs", """class Store {
                    IStore a, b;
                    void A(int x) { a.Save(x); a.Flush(x); }
                    void B(int x) { b.Save(x); b.Flush(x); }
                    void C(int x) { a.Save(x); b.Flush(x); }
                    void D(int x, int y) { a.Save(x); a.Flush(y); }
                }""" ]
                let group = List.exactlyOne r.RepeatedBodies
                Check.equal group.Match FieldsRenamed ""
                Check.equal (group.Definitions |> List.map _.Name) [ "Store.A"; "Store.B" ] ""
            }
            test "static names, other objects' members and different operations remain concrete" {
                let r = analyze [ "Store.cs", """class Store {
                    IStore a, b;
                    void A(int x) { Console.WriteLine(x); }
                    void B(int y) { Debug.WriteLine(y); }
                    void C(int Save) { a.Save(Save); }
                    void D(int Load) { b.Load(Load); }
                    void E(int x) { other.a.Write(x); }
                    void F(int x) { other.b.Write(x); }
                    void Missing1(int x) { _ordersRepository.Delete(x); }
                    void Missing2(int x) { _itemsRepository.Delete(x); }
                    class Nested {
                        void G(int x) { a.Log(x); }
                        void H(int y) { b.Log(y); }
                    }
                }""" ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "window numbering and field binding differ outside a local's scope" {
                let file = Core.analyzeSource "Store.cs" """class Store {
                    int count;
                    int Run(bool reset) {
                        if (reset) { int count = 0; return count; }
                        return count;
                    }
                }"""
                let counts = file.Functions.Head.BodyTokens |> Array.filter (fun t -> t.Text = "count")
                Check.equal (counts |> Array.map _.Window) [| WindowKind.Local; WindowKind.Local; WindowKind.Local |] ""
                Check.equal counts[2].Role BodyRole.Field "the last count reads the field"
            }
            test "local shadowing keeps an unqualified reference local and this selects the field" {
                let f = Core.analyzeSource "Store.cs" """class Store {
                    IStore port;
                    void Run(IStore port) { port.Save(this.port); }
                }"""
                let tokens = f.Functions.Head.BodyTokens |> Array.filter (fun t -> t.Text = "port")
                Check.equal tokens[0].Window WindowKind.Local "shadowing parameter"
                Check.equal tokens[1].Role BodyRole.Field "explicit instance"
            }
            test "VB field and property names ignore case, including Me and shadowing" {
                let source = """Class Store
    Private first, second As IStore
    Public Property Output As IStore
    Sub A(key As Integer)
        Me.FIRST.Save(key)
    End Sub
    Sub B(id As Integer)
        second.Save(ID)
    End Sub
    Sub C(key As Integer)
        output.SAVE(key)
    End Sub
    Sub D(first As IStore, key As Integer)
        FIRST.Save(key)
    End Sub
End Class"""
                let r = analyze [ "Store.vb", source ]
                let g = r.RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed) |> List.exactlyOne
                Check.equal (g.Definitions |> List.map _.Name) [ "Store.A"; "Store.B"; "Store.C" ] ""
            }
            test "F# constructor parameters, class lets and properties are fields" {
                let source = """module M
type Store(input: IStore, other: IStore) =
    let port = other
    member val Output = input with get, set
    member _.Target = other
    member _.A(x) = input.Save(x)
    member _.B(key) = port.Save(key)
    member this.C(y) = this.Output.Save(y)
    member self.D(z) = self.Target.Save(z)
"""
                let r = analyze [ "Store.fs", source ]
                let g = r.RepeatedBodies |> List.find (fun g -> g.Match = FieldsRenamed && g.TokenCount = 6)
                Check.equal (g.Definitions |> List.map _.Name) [ "M.Store.A"; "M.Store.B"; "M.Store.C"; "M.Store.D" ] ""
            }
            test "F# class functions are not fields, and record fields are" {
                let source = """module M
type Helpers() =
    let validate (x: int) = x > 0
    let normalize = fun (x: int) -> x > 0
    let check (x: int) = x > 0
    member _.Check1(v: int) = if validate v then 1 else 0
    member _.Check2(v: int) = if check v then 1 else 0
type Rect =
    { W: float; H: float }
    member this.Wide() = this.W * this.W * 7.5 + 1.0
    member this.Tall() = this.H * this.H * 7.5 + 1.0
"""
                let r = analyze [ "Shapes.fs", source ]
                let renamed = r.RepeatedBodies |> List.filter (fun g -> g.Match = FieldsRenamed)
                Check.equal (renamed |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "M.Rect.Wide"; "M.Rect.Tall" ] ] "functions stay concrete"
                let f = Core.analyzeSource "Shapes.fs" source
                let roles name = f.Functions |> List.find (fun fn -> fn.SimpleName = name) |> _.BodyTokens |> Array.filter (fun t -> t.Role = BodyRole.Field) |> Array.map _.Text
                Check.isEmpty (roles "Check1") "a let with arguments"
            }
            test "F# members are reached only through a self identifier, lets only by name" {
                let r = analyze [ "Store.fs", """module M
type Store(port: IStore) =
    member val Output = port with get, set
    member _.A(x) = Output.Save(x)
    member _.B(x) = port.Save(x)
""" ]
                Check.isEmpty r.RepeatedBodies "an unqualified member name is something else"
            }
            test "fields declared in another part of a partial type in the file count" {
                let cs = analyze [ "Kettle.cs", """class Thermostat {
                    double _low;
                    double LowF() { var c = _low; return c * 9 / 5 + 32; }
                }
                partial class Kettle { double _water; }
                partial class Kettle {
                    double WaterF() { var c = _water; return c * 9 / 5 + 32; }
                }
                class Base { protected int _count; }
                class Derived : Base {
                    int CountF() { var c = _count; return c * 9 / 5 + 32; }
                }""" ]
                let g = List.exactlyOne cs.RepeatedBodies
                Check.equal (g.Definitions |> List.map _.Name) [ "Thermostat.LowF"; "Kettle.WaterF" ] "inherited fields stay out"
                let vbSource = """Class Thermostat
    Private _low As Double
    Function LowF() As Double
        Return _low * 9 + 32
    End Function
End Class
Partial Class Kettle
    Private _water As Double
End Class
Class Kettle
    Function WaterF() As Double
        Return _water * 9 + 32
    End Function
End Class"""
                Check.equal (List.exactlyOne (analyze [ "Kettle.vb", vbSource ]).RepeatedBodies).Match FieldsRenamed "VB"
            }
            test "test and generated file selection applies to renamed fields" {
                let source cls = $"class {cls} {{ IStore port{cls}; void Run() {{ port{cls}.Save(); }} }}"
                let files = [ "A.cs", source "A"; "tests/B.cs", source "B"; "C.g.cs", source "C" ]
                Check.isEmpty (analyze files).RepeatedBodies ""
                for tests, generated, copies in [ true, false, 2; false, true, 2; true, true, 3 ] do
                    let r = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = tests; IncludeGenerated = generated }
                    let g = List.exactlyOne r.RepeatedBodies
                    Check.equal g.Match FieldsRenamed ""
                    Check.equal g.Definitions.Length copies ""
            }
            test "same-line overloads keep separate sites in repeated bodies and copy reports" {
                let first = "void Save(int id) { repository.Save(id); }"
                let second = "void Save(long key) { repository.Save(key); }"
                let scan separator = analyze [ "Service.cs", $"class Service {{\n    {first}{separator}{second}\n}}" ]
                let r = scan " "
                let sites = r.RepeatedBodies.Head.Definitions
                Check.equal (sites |> List.map _.Column) [ 5; 6 + first.Length ] "distinct source columns"
                Check.equal (sites |> List.map _.Line) [ 2; 2 ] "same source line"
                let separate = (scan "\n    ").RepeatedBodies.Head
                Check.equal (separate.Definitions |> List.map _.Name) [ "Service.Save"; "Service.Save" ] "ordinary names stay unchanged"
                use doc = JsonDocument.Parse (Json.render r)
                let definitions = doc.RootElement.GetProperty("repeated_bodies").[0].GetProperty("definitions")
                Check.equal (definitions.GetArrayLength ()) 2 ""
                for i in 0 .. 1 do
                    let expected = $"Service.Save [column {sites[i].Column}]"
                    Check.equal (definitions[i].GetProperty("name").GetString ()) expected "distinct JSON sites"
                    Check.stringContains (Report.render r 10) expected "Markdown"
                    Check.stringContains (Html.render r 10) expected "HTML"
            }
            test "a same-line local function is still contained by its parent" {
                let source = "class A { void Run() { void Inner() { Log(); } Inner(); } }"
                let functions = (Core.analyzeSource "A.cs" source).Functions
                let place name = functions |> List.find (fun fn -> fn.SimpleName = name) |> Place.ofFunction "A.cs"
                Check.isTrue ((place "Run").Span.Contains (place "Inner").Span) "nested helper"
                Check.isFalse ((place "Inner").Span.Contains (place "Run").Span) "outer body extends beyond the helper"
            }
            test "places nest when one's span holds the other's in the same file, ends included" {
                let at path line column endLine endColumn =
                    { Path = path
                      Name = "f"
                      Span =
                        { SourceSpan.Start = { SourcePosition.Line = line; SourcePosition.Column = column }
                          SourceSpan.End = { SourcePosition.Line = endLine; SourcePosition.Column = endColumn } } }
                let outer = at "a.cs" 2 9 6 4
                Check.isTrue (Place.nested outer outer) "the same span"
                Check.isTrue (Place.nested outer (at "a.cs" 2 9 3 1) && Place.nested (at "a.cs" 5 1 6 4) outer) "sharing a start or an end, either way round"
                Check.isTrue (Place.nested outer (at "a.cs" 3 1 5 80)) "lines decide before columns"
                Check.isFalse (Place.nested outer (at "a.cs" 2 8 6 3)) "starting and ending a column earlier"
                Check.isFalse (Place.nested outer (at "a.cs" 4 1 6 5)) "overlapping past its end"
                Check.isFalse (Place.nested outer { outer with Path = "b.cs" }) "another file"
                Check.isFalse (outer.Span.StrictlyContains outer.Span) "a span doesn't strictly contain itself"
            }
            test "renamed copies group, however short, unless a minimum is set" {
                let files =
                    [ "short.cs", """class A {
                        int Left(int x) { return x; }
                        int Right(int renamed) { return renamed; }
                        void Save(int x) { Store(x,x); }
                        void SaveAgain(int y) { Store(y,y); }
                        void Different(int a, int b) { Store(a,b); }
                        void Empty() {}
                        void OtherEmpty() {}
                      }""" ]
                Check.isEmpty (Core.analyzeFiles files { Core.defaultOptions with Thresholds = limit "repeated-bodies" "min-tokens" 10.0 }).RepeatedBodies "under 10 tokens"
                let r = analyze files
                Check.isEmpty r.Clones "too short for windows"
                Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "A.Save"; "A.SaveAgain" ]; [ "A.Left"; "A.Right" ] ] "empty bodies and inconsistent renames aside"
                Check.equal r.Summary.RepeatedBodies 2 ""
                Check.stringContains (Report.render r 10) "## Repeated bodies" ""
                Check.stringContains (Report.render r 10) "Tests aside, and empty bodies." "the floor at min-tokens 0"
                Check.stringContains (Report.render r 10) "| C# | 6 | 2 |" "Markdown language"
                Check.stringContains (Html.render r 10) ">C#<" "HTML language"
                Check.stringContains (Html.render r 10) "Repeated bodies" ""
                use doc = JsonDocument.Parse (Json.render r)
                Check.equal (doc.RootElement.GetProperty("repeated_bodies").GetArrayLength ()) 2 ""
            }
            test "accessors and resets of one name are not copies, renamed or not" {
                let accessors i field =
                    $"""class T{i} {{
                        int {field}; string _n{i};
                        public int F => {field};
                        public int G() {{ return this.{field}; }}
                        public string N {{ get {{ return _n{i}; }} set {{ _n{i} = value; }} }}
                        public void Reset() {{ {field} = 0; }}
                    }}"""
                let real i = $"class R{i} {{ int Sum(int[] xs) {{ var total = 0; foreach (var x in xs) {{ total += x * 2; }} return total; }} }}"
                let files =
                    [ for i in 1 .. 30 -> $"T{i}.cs", accessors i "_value" ]
                    @ [ for i in 1 .. 30 -> $"U{i}.cs", accessors (100 + i) $"_f{i}" ]
                    @ [ "R1.cs", real 1; "R2.cs", real 2 ]
                let r = analyze files
                Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "R1.Sum"; "R2.Sum" ] ] ""
                let used = analyze [ for i in 1 .. 2 -> $"S{i}.cs", $"class S{i} {{ int _a; int A() {{ return _a * 2; }} int B() {{ return Load(_a); }} }}" ]
                Check.equal used.RepeatedBodies.Length 2 "an operation or call on a name still counts"
                let renamed = analyze [ "S.cs", "class S { int _a, _b; int A() { return _a * 2; } int B() { return _b * 2; } }" ]
                Check.equal (List.exactlyOne renamed.RepeatedBodies).Match FieldsRenamed "an operation on a field still counts"
                let vb = analyze [ for i in 1 .. 3 -> $"V{i}.vb", $"Class V{i}\n    Private _v{i} As Integer\n    Property P As Integer\n        Get\n            Return Me._v{i}\n        End Get\n        Set(value As Integer)\n            _v{i} = value\n        End Set\n    End Property\nEnd Class" ]
                Check.isEmpty vb.RepeatedBodies "VB"
                let fs = analyze [ for i in 1 .. 3 -> $"F{i}.fs", $"module F{i}\ntype T(v{i}: int) =\n    let mutable w{i} = 0\n    member _.V = v{i}\n    member _.Reset() = w{i} <- 0\n" ]
                Check.isEmpty fs.RepeatedBodies "F#"
                let applied = analyze [ for i in 1 .. 2 -> $"G{i}.fs", $"module G{i}\ntype T() =\n    member _.Log(x: int) = printfn \"%%d\" x\n" ]
                Check.equal applied.RepeatedBodies.Length 1 "an F# application still counts"
            }
            test "a C# local named me or myclass is a local, not VB's self qualifier" {
                for name in [ "me"; "myclass" ] do
                    let one = $"int F(Item {name}) {{ return {name}.Value; }}"
                    let other = "int G(Item item) { return item.Value; }"
                    for first, second in [ one, other; other, one ] do
                        let r = analyze [ "A.cs", $"class A {{ {first} {second} }}" ]
                        Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name |> List.sort)) [ [ "A.F"; "A.G" ] ] $"{name}, {first} first"
            }
            test "a C# arrow body matches the block of one statement it stands for" {
                let r = analyze [ "Calc.cs", """class Calc {
                    int A(int a) { return Compute(a, 1); }
                    int B(int b) => Compute(b, 1);
                    void C(int c) { Log(c, 2); }
                    void D(int d) => Log(d, 2);
                    int E(int e) { var f = e; return Compute(f, 1); }
                }""" ]
                Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "Calc.A"; "Calc.B" ]; [ "Calc.C"; "Calc.D" ] ] ""
            }
            test "a common forwarding body is one group, however many use it" {
                let files = [ for i in 1 .. 60 -> $"S{i}.cs", $"class S{i} {{ void Save(int id) {{ repository.Save(id, DateTime.Now); }} }}" ]
                let groups = (analyze files).RepeatedBodies
                Check.equal (groups |> List.map _.Definitions.Length) [ 60 ] ""
            }
            test "min-tokens is a whole number" {
                for bad in [ -1.0; 2.5 ] do
                    Check.isNonEmpty (Thresholds.problems (limit "repeated-bodies" "min-tokens" bad)) (string bad)
                Check.isEmpty (Thresholds.problems (limit "repeated-bodies" "min-tokens" 0.0)) ""
            }
            test "named arguments, initializer members and qualified names are not locals" {
                let r = analyze [ "Build.cs", """class Build {
                    void A(int count) { Make(count: count); }
                    void B(int size) { Make(size: size); }
                    Opt C(int width) { return new Opt { width = width }; }
                    Opt D(int height) { return new Opt { height = height }; }
                    void E(int x, int y) { this.x = x; this.y = y; }
                    void F(int w, int h) { this.w = w; this.h = h; }
                    object G(int left) { return new { left = left }; }
                    object H(int right) { return new { right = right }; }
                }""" ]
                Check.isEmpty r.RepeatedBodies ""
            }
            test "a VB initializer's members and named arguments are not locals" {
                let source = """Class Build
    Function A(low As Integer) As Reading
        Return New Reading With {.low = low}
    End Function
    Function B(high As Integer) As Reading
        Return New Reading With {.high = high}
    End Function
    Sub C(low As Integer)
        Make(low:=low)
    End Sub
    Sub D(high As Integer)
        Make(high:=high)
    End Sub
End Class"""
                Check.isEmpty (analyze [ "Build.vb", source ]).RepeatedBodies ""
            }
            test "F# named arguments and record labels are not locals, and a self identifier is" {
                let source = """module M
let a count = make(count = count)
let b size = make(size = size)
let c width = { width = width }
let d height = { height = height }
let e left = {| left = left |}
let f right = {| right = right |}
let g (top: Opt) = { top with top = 1 }
let h (bottom: Opt) = { bottom with bottom = 1 }
type T() =
    member this.Add(v) = this.Push(v) + 1
type U() =
    member self.Add(v) = self.Push(v) + 1
"""
                let g = List.exactlyOne (analyze [ "Build.fs", source ]).RepeatedBodies
                Check.equal (g.Definitions |> List.map _.Name) [ "M.T.Add"; "M.U.Add" ] ""
            }
            test "an F# comparison passed to a function is no named argument" {
                let source = """module M
let make a = a
let f x = ignore (x = 1)
let g y = ignore (y = 1)
let h x = ignore(x = 1)
let i y = ignore(y = 1)
let j count = make (count = count)
let k size = make (size = size)
let l count = make(count = count)
let m size = make(size = size)
let n x = Some (x = 3)
let o y = Some (y = 3)
let p x = Some(x = 3)
let q y = Some(y = 3)
"""
                let groups = (analyze [ "Build.fs", source ]).RepeatedBodies
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "M.f"; "M.g"; "M.h"; "M.i" ]; [ "M.j"; "M.k"; "M.l"; "M.m" ]; [ "M.n"; "M.o"; "M.p"; "M.q" ] ] ""
            }
            test "F# names passed to a constructor, a method or a union case's fields are named arguments" {
                for gap in [ " "; "" ] do
                    let source = $"""module M
type Fish(count: int, size: int) =
    member _.Count = count
type Size =
    | Size of width: int * height: int
let a count = Fish{gap}(count = count)
let b size = Fish{gap}(size = size)
let c (b: Builder) count = b.Make{gap}(count = count)
let d (b: Builder) size = b.Make{gap}(size = size)
let e width height = Size{gap}(width = width, height = height)
let f height width = Size{gap}(height = height, width = width)
"""
                    Check.isEmpty (analyze [ "Build.fs", source ]).RepeatedBodies $"gap '{gap}'"
            }
            test "an F# name the file doesn't declare is taken to name its arguments" {
                for gap in [ " "; "" ] do
                    let source = $"module M\nopen Builders\nlet a count = build{gap}(count = count)\nlet b size = build{gap}(size = size)\nlet c count = Factory.Make{gap}(count = count)\nlet d size = Factory.Make{gap}(size = size)\n"
                    Check.isEmpty (analyze [ "Build.fs", source ]).RepeatedBodies $"gap '{gap}'"
            }
            test "an F# function or union case the file declares is found by its qualified name" {
                let source = """module M
module Helpers =
    let check b = b
type Shape =
    | Flag of bool
module Inner =
    type Kind =
        | Mark of bool
let a x = Helpers.check (x = 1)
let b y = Helpers.check (y = 1)
let c x = M.Helpers.check (x = 2)
let d y = M.Helpers.check (y = 2)
let e x = M.Shape.Flag (x = 3)
let f y = M.Shape.Flag (y = 3)
let g x = Inner.Kind.Mark (x = 4)
let h y = Inner.Kind.Mark (y = 4)
let i x = Inner.Mark (x = 5)
let j y = Inner.Mark (y = 5)
"""
                let groups = (analyze [ "Build.fs", source ]).RepeatedBodies
                let expected = [ for a, b in [ "a", "b"; "c", "d"; "e", "f"; "g", "h"; "i", "j" ] -> [ "M." + a; "M." + b ] ]
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name) |> List.sort) expected "each compares"
            }
            test "an F# qualified name no declaration's path ends with is taken to name its arguments" {
                let source = """module M
type Command =
    | Create of id: int
let a count = Factory.Create(count = count)
let b size = Factory.Create(size = size)
let c count = Command.Create(count = count)
let d size = Command.Create(size = size)
"""
                let groups = (analyze [ "Build.fs", source ]).RepeatedBodies
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "M.c"; "M.d" ] ] "Factory.Create isn't the case Command.Create"
            }
            test "an F# qualified new constructs a class of the file only if declared under that path" {
                let source = """module M
type MemoryStream(count: int) =
    member _.Count = count
let a buffer = new System.IO.MemoryStream(buffer = buffer)
let b capacity = new System.IO.MemoryStream(capacity = capacity)
let c x = new M.MemoryStream(x = 1)
let d y = new M.MemoryStream(y = 1)
"""
                let groups = (analyze [ "Streams.fs", source ]).RepeatedBodies
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "M.c"; "M.d" ] ] "System.IO.MemoryStream takes buffer and capacity by name; M.MemoryStream takes only count"
            }
            test "an F# file of thousands of bindings, each calling the one before, still tells named arguments from comparisons" {
                let bindings = [ for i in 1 .. 3000 -> $"let v{i} n = v{i - 1} (n)" ] |> String.concat "\n"
                let source = $"""module M
type Fish(count: int, size: int) =
    member _.Count = count
let v0 n = n
{bindings}
let a count = Fish(count = count)
let b size = Fish(size = size)
let c x xs = List.contains (x = 1) xs
let d y xs = List.contains (y = 1) xs
let e count = Inner.Fish.Make(count = count)
let f size = Inner.Fish.Make(size = size)
"""
                let groups = (analyze [ "Many.fs", source ]).RepeatedBodies
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name)) [ [ "M.c"; "M.d" ] ] ""
            }
            test "an F# comparison passed to a lowercase function of a module the file doesn't declare is no named argument" {
                let source = """module M
let t1 (x: int) (s: string) =
    let n = s.Length + x
    Expect.isTrue (x = 1) "first check"
    Expect.isTrue (n > 2) "second check"
    printfn "%d %d" x n
let t2 (y: int) (s: string) =
    let n = s.Length + y
    Expect.isTrue (y = 1) "first check"
    Expect.isTrue (n > 2) "second check"
    printfn "%d %d" y n
let a x xs = List.contains (x = 1) xs
let b y xs = List.contains (y = 1) xs
"""
                let groups = (analyze [ "Tests.fs", source ]).RepeatedBodies
                Check.equal (groups |> List.map (fun g -> g.Definitions |> List.map _.Name) |> List.sort) [ [ "M.a"; "M.b" ]; [ "M.t1"; "M.t2" ] ] "each compares"
            }
            test "an F# PascalCase static method the file doesn't declare takes named arguments" {
                let source = """module M
let a count = Factory.Make(count = count)
let b size = Factory.Make(size = size)
let c count = Lib.Factory.Make (count = count)
let d size = Lib.Factory.Make (size = size)
"""
                Check.isEmpty (analyze [ "Build.fs", source ]).RepeatedBodies ""
            }
            test "VB bodies match whatever their case" {
                let source = """Class Acc
    Private _x As Integer
    Function A(acc As Integer) As Integer
        Return acc + Me._x
    End Function
    Function B(ACC As Integer) As Integer
        return ACC + me._X
    End Function
End Class"""
                let g = List.exactlyOne (analyze [ "Acc.vb", source ]).RepeatedBodies
                Check.equal g.Match Exact "exact"
                Check.equal g.Definitions.Length 2 ""
            }
        ]
        testList "detection" [
            test "hundreds of copies of one body pair up in seconds, each with its own lines" {
                let count = 800
                let body = [ for i in 1 .. 26 -> $"step{i}" ]
                let copies = [ for i in 1 .. count -> csUnitAt $"F{i}.cs" i body ]
                let longer = csUnitAt "Longer.cs" 5 ([ "before1"; "before2" ] @ body)
                let clock = System.Diagnostics.Stopwatch.StartNew ()
                let clones, families = Clones.analyzeWith Clones.defaults (longer :: copies)
                Check.isTrue (clock.Elapsed.TotalSeconds < 10.0) $"{clock.Elapsed}"
                Check.equal clones.Length (count + 1) ""
                let second = clones |> List.find (fun c -> c.Place.Path = "F2.cs")
                Check.equal second.Partners.Length count "every other copy and the longer body"
                let linesWith path = second.Partners |> List.find (fun p -> p.Place.Path = path) |> fun p -> p.OwnLines, p.PartnerLines
                Check.equal (linesWith "F7.cs") ([ range 3 28 ], [ range 8 33 ]) "a copy"
                Check.equal (linesWith "Longer.cs") ([ range 3 28 ], [ range 8 33 ]) "within a longer body"
                Check.equal (List.exactlyOne families).Members.Length (count + 1) ""
            }
            test "renamed copies are clones of each other, line for line" {
                let r = analyze [ "A.cs", csClass "A" "Customers"; "B.cs", csClass "B" "Orders" ]
                match r.Clones with
                | [ a; b ] ->
                    Check.equal (a.Place.Path, b.Place.Path) ("A.cs", "B.cs") "ordered by place on a tie"
                    Check.equal (a.Density, a.ClonedWindows, a.TotalWindows) (1.0, 37, 37) "56 body tokens"
                    let p = a.Partners.Head
                    Check.equal a.Partners [ { Place = b.Place; SharedWindows = 37; OwnLines = [ range 3 9 ]; PartnerLines = [ range 3 9 ]; Entropy = p.Entropy } ] ""
                    Check.isTrue (p.Entropy >= Clones.minEntropy) "kept at the default floor"
                | other -> failtestf "expected two clones, got %A" other
            }
            test "each language finds its own" {
                for files in [ [ "A.vb", vbClass "A" "Customers"; "B.vb", vbClass "B" "Orders" ]
                               [ "A.fs", fsModule "A" "Customers"; "B.fs", fsModule "B" "Orders" ] ] do
                    Check.equal (analyze files).Clones.Length 2 (fst files.Head)
            }
            test "languages are indexed apart" {
                let units = [ csUnit "a.cs" shared; unitOf SourceLanguage.VisualBasic "b.vb" 1 shared ]
                Check.isEmpty (detect 0.0 1 units) ""
            }
            test "a unit alone, or with too few windows, is no clone" {
                Check.isEmpty (detect 0.0 1 [ csUnit "a.cs" shared ]) "alone"
                let short = List.truncate 5 shared
                Check.isEmpty (detect 0.0 1 [ csUnit "a.cs" short; csUnit "b.cs" short ]) "two windows each"
            }
            test "a short unit is still a partner of a longer one" {
                let found = detectAt 0.0 0.0 1 [ csUnit "a.cs" shared; csUnit "b.cs" (List.truncate 5 shared) ]
                Check.equal (found |> List.map (fun c -> c.Place.Path, c.ClonedWindows)) [ "a.cs", 2 ] ""
            }
            test "density is the share of cloned windows, and min-density filters on it" {
                let units = [ csUnit "a.cs" (shared @ uniqueTail); csUnit "b.cs" shared ]
                let found = detect 0.0 1 units
                Check.equal (found |> List.map (fun c -> c.Place.Path, c.ClonedWindows, c.TotalWindows)) [ "b.cs", 3, 3; "a.cs", 3, 9 ] ""
                Check.equal (detect 0.5 1 units |> List.map _.Place.Path) [ "b.cs" ] ""
            }
            test "a partner lists the shared lines on both sides" {
                let units = [ csUnit "a.cs" (uniqueTail @ shared); unitOf SourceLanguage.CSharp "b.cs" 20 (shared @ [ for i in 1 .. 6 -> $"other {i}" ]) ]
                let a = detect 0.0 1 units |> List.find (fun c -> c.Place.Path = "a.cs")
                let p = a.Partners.Head
                Check.equal (p.OwnLines, p.PartnerLines) ([ range 8 13 ], [ range 21 26 ]) ""
            }
            test "matches hold every partner pair, with its lines, once" {
                let body = [ for i in 1 .. 26 -> $"step{i}" ]
                let extra name = [ for i in 1 .. 8 -> $"{name}{i}" ]
                let units =
                    [ for i in 1 .. 4 do yield csUnitAt $"Copy{i}.cs" i body
                      for i in 1 .. 3 do yield csUnitAt $"Longer{i}.cs" i (extra "before" @ body)
                      yield csUnitAt "Alone.cs" 1 (body @ extra "after")
                      yield csUnitAt "Long.cs" 1 (List.truncate 25 body @ [ for i in 1 .. 300 -> $"other{i}" ]) ]
                let clones, matches, _ = Clones.analyzeAll Clones.defaults units
                Check.isFalse (clones |> List.exists (fun c -> c.Place.Path = "Long.cs")) "below the density floor"
                Check.isTrue (clones |> List.exists (fun c -> c.Partners |> List.exists (fun p -> p.Place.Path = "Long.cs"))) "a partner still"
                let ordered (a, b) = min a b, max a b
                let side (m: CloneMember) = m.Definition.Path, m.Lines
                let listed =
                    [ for c in clones do
                          for p in c.Partners do
                              ordered ((c.Place.Path, p.OwnLines), (p.Place.Path, p.PartnerLines)), p.SharedWindows ]
                    |> List.distinct
                    |> List.sort
                let matched =
                    [ for m in matches do
                          let pairs =
                              if m.Others.IsEmpty then
                                  [ for i, a in List.indexed m.Definitions do for b in List.skip (i + 1) m.Definitions -> a, b ]
                              else List.allPairs m.Definitions m.Others
                          for a, b in pairs do ordered (side a, side b), m.SharedWindows ]
                    |> List.sort
                Check.equal matched listed ""
                Check.equal matches.Length 8 "two bodies with copies, and six pairs of the four bodies"
            }
            test "two bodies that use different locals for the same windows have one entropy, and one limit" {
                let block name = $"{name}.Total = {name}.Price * {name}.Count + {name}.Fee; {name}.Save({name}.Total); {name}.Log({name}.Price);"
                let onX, onY = block "x", block "y"
                let source =
                    "class A {\n"
                    + $"void Twice(Item x, Item y) {{\n{onX}\nFirst();\n{onY}\n}}\n"
                    + $"void Again(Item x) {{\n{onX}\nSecond(1, 2, 3);\n{onX}\n}}\n}}\n"
                let clonesAt floor = (Core.analyzeFiles [ "A.cs", source ] { Core.defaultOptions with Thresholds = limit "clones" "min-entropy" floor }).Clones
                let bits = clonesAt 0.0 |> List.collect _.Partners |> List.map _.Entropy
                Check.equal bits.Length 2 "each is the other's partner"
                Check.equal bits.Head bits[1] "whichever is asked"
                Check.equal (clonesAt bits.Head).Length 2 "both stay at their entropy"
                Check.isEmpty (clonesAt (bits.Head + 0.001)) "and both go just above it"
            }
            test "JSON tells copies on one line from one inside another" {
                let method name = $"int {name}(int a, int b) {{ var c = a * b + Foo(a); var d = c - b; if (d > c) {{ Bar(c, d); return d * 2; }} Baz(a, d); return c + d; }}"
                let first, second = method "M1", method "M2"
                use doc = JsonDocument.Parse (Json.render (analyze [ "A.cs", $"class A {{ {first} {second} }}" ]))
                let copies = doc.RootElement.GetProperty("clone_matches").[0].GetProperty "definitions"
                let at (i: int) (key: string) = copies[i].GetProperty("definition").GetProperty(key).GetInt32 ()
                Check.equal (copies.GetArrayLength ()) 2 ""
                Check.equal (at 0 "column", at 0 "end_column") (11, 11 + first.Length) ""
                Check.equal (at 1 "column") (12 + first.Length) ""
            }
            test "a unit is no partner of one it contains or lies within" {
                let outer = csUnit "a.cs" (shared @ uniqueTail)
                let inner = { unitOf SourceLanguage.CSharp "a.cs" 2 shared with Place = place "a.cs" 2 10 }
                Check.isEmpty (detect 0.0 1 [ outer; inner ]) ""
            }
            test "min-shared-windows drops partners that share fewer" {
                let units = [ csUnit "a.cs" shared; csUnit "b.cs" shared ]
                Check.equal (detect 0.0 3 units).Length 2 "at 3"
                Check.isEmpty (detect 0.0 4 units) "at 4"
            }
            test "a window repeated on one side matches only as often as it occurs on the other" {
                let ticks n = List.replicate n "tick ( ) ;"
                let a = csUnit "a.cs" (ticks 9)
                let b = csUnit "b.cs" (ticks 5 @ [ "flush ( ) ;"; "stop ( ) ;"; "done ( ) ;" ])
                Check.isEmpty (detectAt 0.0 0.0 3 [ a; b ]) "two shared occurrences are below 3"
                let found = detectAt 0.0 0.0 2 [ a; b ] |> List.find (fun c -> c.Place.Path = "a.cs")
                Check.equal (found.Partners |> List.map _.SharedWindows) [ 2 ] "shared"
                Check.equal (found.ClonedWindows, found.TotalWindows) (2, 6) "density counts matched windows only"
                Check.equal found.Partners.Head.OwnLines [ range 2 6 ] "own lines of the first two windows"
                Check.equal found.Partners.Head.PartnerLines [ range 2 6 ] "partner lines of its two tick windows"
            }
            test "pairs sharing the same windows form one family; a definition with two copied blocks is in two" {
                let moved = [ for i in 1 .. 6 -> $"moved{i} ( arg{i} ) ;" ]
                let units =
                    [ csUnit "hub.cs" (shared @ moved)
                      csUnit "a.cs" (shared @ uniqueTail)
                      csUnit "b.cs" (shared @ [ for i in 1 .. 6 -> $"else {i}" ])
                      csUnit "c.cs" (moved @ [ for i in 1 .. 6 -> $"last {i}" ]) ]
                let settings = { Clones.defaults with Window = 4; MinDensity = 0.0; MinSharedWindows = fun _ -> 3 }
                let clones, families = Clones.analyzeWith settings units
                Check.equal clones.Length 4 ""
                let summary = families |> List.map (fun f -> f.CopiedLines, f.Pairs, f.Members |> List.map (fun m -> m.Definition.Path, m.Lines))
                Check.equal summary
                    [ 18, 3, [ "a.cs", [ range 2 7 ]; "b.cs", [ range 2 7 ]; "hub.cs", [ range 2 7 ] ]
                      12, 1, [ "c.cs", [ range 2 7 ]; "hub.cs", [ range 8 13 ] ] ] "hub.cs doesn't chain c.cs to a.cs and b.cs"
            }
            test "a whole copy stays out of the family of a block it has in common with others" {
                let body = shared @ [ for i in 1 .. 12 -> $"step{i} ( arg{i} ) ;" ]
                let units = [ csUnit "a.cs" body; csUnit "b.cs" body; csUnit "x.cs" (shared @ uniqueTail) ]
                let settings = { Clones.defaults with Window = 4; MinDensity = 0.0; MinSharedWindows = fun _ -> 3 }
                let summary =
                    Clones.analyzeWith settings units
                    |> snd
                    |> List.map (fun f -> f.CopiedLines, f.Pairs, f.Members |> List.map (fun m -> m.Definition.Path))
                Check.equal summary [ 36, 1, [ "a.cs"; "b.cs" ]; 18, 2, [ "a.cs"; "b.cs"; "x.cs" ] ] "a.cs and b.cs share 15 windows, 3 with x.cs"
            }
            test "pairs meet at a partner below min-density too" {
                let body = shared @ [ for i in 1 .. 12 -> $"step{i} ( arg{i} ) ;" ]
                let long = shared @ [ for i in 1 .. 40 -> $"own{i} ( arg{i} ) ;" ]
                let units = [ csUnit "a.cs" body; csUnit "b.cs" body; csUnit "x.cs" long ]
                let settings = { Clones.defaults with Window = 4; MinDensity = 0.2; MinSharedWindows = fun _ -> 3 }
                let clones, families = Clones.analyzeWith settings units
                Check.equal (clones |> List.map _.Place.Path |> List.sort) [ "a.cs"; "b.cs" ] "x.cs is below min-density"
                let summary = families |> List.map (fun f -> f.CopiedLines, f.Pairs, f.Members |> List.map (fun m -> m.Definition.Path))
                Check.equal summary [ 36, 1, [ "a.cs"; "b.cs" ]; 18, 2, [ "a.cs"; "b.cs"; "x.cs" ] ] "a.cs ~ x.cs and b.cs ~ x.cs share the same block"
            }
            test "partners come most shared first, and density counts only kept partners" {
                let units = [ csUnit "a.cs" (shared @ uniqueTail); csUnit "b.cs" shared; csUnit "c.cs" (shared @ uniqueTail) ]
                let a = detect 0.0 4 units |> List.find (fun c -> c.Place.Path = "a.cs")
                Check.equal (a.Partners |> List.map (fun p -> p.Place.Path, p.SharedWindows)) [ "c.cs", 9 ] "b shares only 3"
                Check.equal a.ClonedWindows 9 ""
            }
            test "shared tokens are counted once each" {
                Check.equal (Clones.tokenEntropy [ token 1 "a"; token 1 "b"; token 2 "a"; token 2 "b" ]) 1.0 "two tokens, equally often"
                Check.equal (Clones.tokenEntropy [ { token 1 "a" with Window = WindowKind.Local }; token 1 "a" ]) 1.0 "a local is not the name it shadows"
                Check.isTrue (Clones.tokenEntropy (closers |> List.map (token 1)) < Clones.minEntropy) "closers"
            }
            test "min-entropy drops partners that share only repetitive lines" {
                let units = [ csUnit "a.cs" closers; csUnit "b.cs" closers ]
                Check.isEmpty (detect 0.0 1 units) "at the default"
                Check.equal (detectAt 0.0 0.0 1 units |> List.map _.Place.Path) [ "a.cs"; "b.cs" ] "at 0"
            }
            test "a partner carries the entropy its shared windows were filtered on" {
                let units = [ csUnit "a.cs" (shared @ closers); csUnit "b.cs" shared; csUnit "c.cs" closers ]
                let partnersAt floor = detectAt floor 0.0 1 units |> List.find (fun c -> c.Place.Path = "a.cs") |> _.Partners
                let bits path = partnersAt 0.0 |> List.find (fun p -> p.Place.Path = path) |> _.Entropy
                let tokensOf lines = lines |> List.map (token 1)
                Check.equal (bits "b.cs") (Clones.tokenEntropy (tokensOf shared)) "shared"
                Check.equal (bits "c.cs") (Clones.tokenEntropy (tokensOf closers)) "closers"
                for floor in [ bits "c.cs"; bits "b.cs" ] do
                    Check.isTrue (partnersAt floor |> List.forall (fun p -> p.Entropy >= floor)) $"kept at {floor}"
                Check.equal (partnersAt (bits "c.cs" + 0.001) |> List.map _.Place.Path) [ "b.cs" ] "closers drop just above theirs"
            }
            test "density counts only partners above min-entropy" {
                let a = csUnit "a.cs" (shared @ closers)
                let units = [ a; csUnit "b.cs" shared; csUnit "c.cs" closers ]
                let found = detect 0.0 1 units
                Check.equal (found |> List.map (fun c -> c.Place.Path, c.ClonedWindows, c.TotalWindows)) [ "b.cs", 3, 3; "a.cs", 3, 11 ] "c shares only closers"
                let a = detectAt 0.0 0.0 1 units |> List.find (fun c -> c.Place.Path = "a.cs")
                Check.equal (a.ClonedWindows, a.Partners.Length) (8, 2) "at 0"
            }
            test "tests and test files are left out" {
                let r = Core.analyzeFiles [ "tests/A.cs", csClass "A" "Customers"; "tests/B.cs", csClass "B" "Orders" ] Core.defaultOptions
                Check.isEmpty r.Clones ""
            }
            test "IncludeTests compares test code and marks it" {
                let files = [ "tests/A.cs", csClass "A" "Customers"; "tests/B.cs", csClass "B" "Orders"; "C.cs", csClass "C" "Invoices" ]
                let r = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = true }
                Check.equal (r.Clones |> List.map _.Place.Path |> List.sort) [ "C.cs"; "tests/A.cs"; "tests/B.cs" ] "test code is compared"
                Check.isNonEmpty r.Duplicates "and near-duplicates"
                let md = Report.render r 10
                Check.stringContains md "Test code included, marked (test)" ""
                Check.stringContains md "(tests/A.cs:2-10) (test)" ""
                Check.isFalse (md.Contains "(C.cs:2-10) (test)") "production code is not marked"
                Check.stringContains (Html.render r 10) "(tests/A.cs:2-10) (test)" ""
                use doc = System.Text.Json.JsonDocument.Parse (Json.render r)
                let root = doc.RootElement
                Check.isTrue (root.GetProperty("duplicates_in_tests").GetBoolean ()) ""
                let marks =
                    [ for c in root.GetProperty("clones").EnumerateArray () ->
                          let d = c.GetProperty "definition"
                          d.GetProperty("path").GetString (), d.GetProperty("test").GetBoolean () ]
                    |> List.sort
                Check.equal marks [ "C.cs", false; "tests/A.cs", true; "tests/B.cs", true ] ""
                let off = Core.analyzeFiles files Core.defaultOptions
                Check.isEmpty off.Clones "off by default"
                Check.stringContains (Report.render off 10) "Tests aside" ""
            }
        ]
        testList "reports" [
            let files = [ for c in [ "A"; "B"; "C"; "D"; "E" ] -> $"{c}.cs", csClass c c ]
            test "Markdown lists the top families and five members each" {
                let md = Report.render (analyze (files @ [ "F.cs", csClass "F" "F" ])) 1
                Check.stringContains md "## Cloned code" ""
                Check.stringContains md "1 family among 6 cloned definitions and their partners." ""
                Check.stringContains md "| 42 | 6 | 15 | `A.Load` (A.cs:2-10): lines 3-9<br>" ""
                Check.stringContains md "`E.Load` (E.cs:2-10): lines 3-9<br>and 1 more |" ""
                Check.stringContains md "| Cloned definitions | 6 |" ""
                Check.stringContains md "| Clone families | 1 |" ""
            }
            test "JSON lists every clone, and copies of one body as one match" {
                use doc = JsonDocument.Parse (Json.render (analyze files))
                let clones = doc.RootElement.GetProperty "clones"
                Check.equal (clones.GetArrayLength ()) 5 ""
                let first = clones[0]
                Check.equal (first.GetProperty("definition").GetProperty("path").GetString ()) "A.cs" ""
                Check.equal (first.GetProperty("density").GetDouble ()) 1.0 ""
                Check.equal (first.GetProperty("partner_count").GetInt32 ()) 4 ""
                Check.equal [ for m in first.GetProperty("matches").EnumerateArray () -> m.GetProperty("$ref").GetString () ] [ "#/clone_matches/0" ] ""
                let matches = doc.RootElement.GetProperty "clone_matches"
                Check.equal (matches.GetArrayLength ()) 1 ""
                let copies = matches[0].GetProperty "definitions"
                Check.equal (copies.GetArrayLength ()) 5 ""
                Check.equal (copies[0].GetProperty("lines").[0].GetProperty("end_line").GetInt32 ()) 9 ""
                Check.equal (matches[0].GetProperty("others").GetArrayLength ()) 0 ""
                let bits = matches[0].GetProperty("entropy").GetDouble ()
                Check.equal bits (System.Math.Round ((analyze files).Clones.Head.Partners.Head.Entropy, 3)) "rounded like other numbers"
                Check.isTrue (bits >= Clones.minEntropy) ""
                Check.equal (doc.RootElement.GetProperty("summary").GetProperty("clones").GetInt32 ()) 5 ""
                Check.equal (doc.RootElement.GetProperty("summary").GetProperty("clone_families").GetInt32 ()) 1 ""
                let family = doc.RootElement.GetProperty("clone_families").[0]
                Check.equal (family.GetProperty("copied_lines").GetInt32 (), family.GetProperty("pairs").GetInt32 ()) (35, 10) ""
                let first = family.GetProperty("definitions").[0]
                Check.equal (first.GetProperty("definition").GetProperty("path").GetString ()) "A.cs" ""
                Check.equal (first.GetProperty("lines").[0].GetProperty("end_line").GetInt32 ()) 9 ""
            }
            test "a baseline without clone matches still reads" {
                let json = Json.render (analyze files)
                let old = System.Text.Json.Nodes.JsonNode.Parse json
                Check.isTrue (old.AsObject().Remove "clone_matches") "removed"
                Check.equal (Json.readQueue (old.ToJsonString ())) (Json.readQueue json) ""
            }
            test "HTML has a section that honours top" {
                let others = [ for c in [ "P"; "Q"; "R" ] -> $"{c}.vb", vbClass c c ]
                let html = Html.render (analyze (files @ others)) 1
                Check.stringContains html "<section id=\"clones\"><h2>Cloned code</h2>" ""
                Check.stringContains html "<li><code>A.Load</code> (A.cs:2-10): lines 3-9</li>" ""
                Check.stringContains html "and 1 more; use" ""
            }
            test "none says so" {
                Check.stringContains (Report.render (analyze [ "A.cs", csClass "A" "A" ]) 25) $"under {Clones.window + 2} body tokens.\n\n_none_\n" ""
            }
        ]
        test "thresholds are checked" {
            Check.equal (Thresholds.problems (Map [ "clones", Map [ "min-density", 1.5; "min-shared-windows", 0.0 ] ]))
                [ "clones.min-density should be between 0 and 1"; "clones.min-shared-windows should be a whole number above 0" ] ""
            Check.equal ((Thresholds.withDefaults Map.empty).MinDensity) 0.2 ""
            Check.equal (Thresholds.problems (limit "clones" "window-tokens" 1.0)) [ "clones.window-tokens should be a whole number of at least 2" ] ""
            Check.equal (Thresholds.problems (limit "clones" "window" 4.0)) [ "unknown threshold clones.window" ] "lines no longer make windows"
            Check.equal (Thresholds.problems (limit "clones" "min-entropy" -0.5)) [ "clones.min-entropy should be a number of at least 0" ] ""
            Check.isEmpty (Thresholds.problems (limit "clones" "min-entropy" 0.0)) "0 turns it off"
            Check.equal ((Thresholds.withDefaults Map.empty).MinEntropy) 2.5 ""
            Check.equal ((Thresholds.withDefaults Map.empty).WindowTokens) (float Clones.window) ""
        }
        test "VB and F# shared-window floors follow min-shared-windows unless set" {
            let floors own =
                let t = Thresholds.withDefaults own
                [ t.MinSharedWindows; t.MinSharedWindowsVB; t.MinSharedWindowsFSharp ]
            Check.equal (floors Map.empty) [ 6.0; 5.0; 3.0 ] "defaults"
            Check.equal (floors (limit "clones" "min-shared-windows" 12.0)) [ 12.0; 10.0; 6.0 ] "in the defaults' proportion"
            Check.equal (floors (limit "clones" "min-shared-windows" 1.0)) [ 1.0; 1.0; 1.0 ] "never under 1"
            Check.equal (floors (Map [ "clones", Map [ "min-shared-windows", 12.0; "min-shared-windows-fsharp", 2.0 ] ])) [ 12.0; 10.0; 2.0 ] "F# set"
            Check.equal (Thresholds.problems (limit "clones" "min-shared-windows-vb" 0.0)) [ "clones.min-shared-windows-vb should be a whole number above 0" ] ""
            Check.stringContains (Report.clonesIntro (Thresholds.withDefaults Map.empty) false) "sharing at least 6 windows (5 in VB, 3 in F#)" ""
        }
        test "each language's shared-window floor applies to its own definitions" {
            let units language = [ unitOf language "a" 1 shared; unitOf language "b" 1 shared ]
            let found language =
                Clones.detectWith { Window = 4; MinDensity = 0.0; MinEntropy = 0.0; MinSharedWindows = fun l -> if l = SourceLanguage.FSharp then 3 else 4 } (units language)
            Check.equal (found SourceLanguage.FSharp).Length 2 "3 shared windows meet F#'s 3"
            Check.isEmpty (found SourceLanguage.CSharp) "but not C#'s 4"
        }
        test "the intro names the entropy floor" {
            Check.stringContains (Report.clonesIntro (Thresholds.withDefaults Map.empty) false) "under 2.5 bits a token" ""
            Check.stringContains (Report.clonesIntro (Thresholds.withDefaults (limit "clones" "min-entropy" 3.0)) false) "under 3 bits a token" ""
        }
        test "the window comes from the thresholds" {
            let source cls = $"class {cls} {{\n  void M() {{\n    a();\n    b();\n    c();\n    d();\n    e();\n  }}\n}}\n"
            let files = [ "A.cs", source "A"; "B.cs", source "B" ]
            let at window = { Core.defaultOptions with Thresholds = limit "clones" "window-tokens" window }
            Check.equal ((Core.analyzeFiles files (at 19.0)).Clones |> List.map _.TotalWindows) [] "20 tokens are too few for windows of 19"
            Check.equal ((Core.analyzeFiles files (at 8.0)).Clones |> List.map _.TotalWindows) [ 13; 13 ] "windows of 8"
            Check.stringContains (Report.clonesIntro (Thresholds.withDefaults (limit "clones" "window-tokens" 8.0)) false) "Each run of 8 body tokens" ""
        }
    ]

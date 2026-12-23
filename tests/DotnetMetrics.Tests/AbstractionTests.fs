module DotnetMetrics.Tests.AbstractionTests

open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private files = [ "src/A.cs", "class A { int M(int x) { return x + 1; } }\n" ]

let private analyzed abstractions = Core.analyzeFiles files { Core.defaultOptions with Abstractions = abstractions }

let private site name line = { Path = "src/A.cs"; Name = name; Line = line; Column = 1; EndLine = line + 2; EndColumn = 2 }

let private found =
    { Pattern = "Guard(?a, nameof(?a))"
      Size = 9
      Arity = 1
      Uses = 3
      Saving = 8
      Sites = [ site "A.M" 1; site "A.N" 5; site "A.O" 9; site "A.P" 13 ]
      Gaps = 0 }

let private withFound list = { analyzed true with Abstractions = Some list }

let private json (r: AnalysisResult) = JsonDocument.Parse (Json.render r)

/// A class of methods, each with the given parameters and body.
let private cs name (methods: (string * string * string) list) =
    let ms = methods |> List.map (fun (m, ps, body) -> $"    void {m}({ps})\n    {{\n        {body}\n    }}\n") |> String.concat ""
    $"class {name}\n{{\n{ms}}}\n"

let private search (limits: Limits) files =
    (Core.analyzeFiles files { Core.defaultOptions with Thresholds = limits }).Abstractions |> Option.defaultValue []

let private patterns limits files = search limits files |> List.map _.Pattern

let private sharedRuns files = (Core.analyzeFiles files Core.defaultOptions).SharedRuns |> Option.defaultValue []

let private runPatterns files = sharedRuns files |> List.map _.Pattern

/// The one opportunity found; any other count fails the test.
let private one (found: Abstraction list) =
    match found with
    | [ a ] -> a
    | _ -> failtestf "expected one, found %A" (found |> List.map _.Pattern)

/// A C# file of class A's methods.
let private inCs methods = [ "src/A.cs", cs "A" methods ]

/// An F# file of module A's definitions.
/// Limits under which any two definitions pair, and any pattern counts.
let private anyCopy =
    Map [ "abstractions", Map [ "min-size", 1.0 ]
          "duplicates", Map [ "min-tokens-fsharp", 1.0; "max-distance", 1.0 ] ]

let private inFs definitions = [ "src/A.fs", "module A\n\n" + String.concat "" definitions ]

/// A VB file of class A's methods, each a Sub with the given parameters and lines.
let private inVb (methods: (string * string * string list) list) =
    let ms = methods |> List.map (fun (m, ps, body) -> $"    Sub {m}({ps})\n" + String.concat "" [ for l in body -> $"        {l}\n" ] + "    End Sub\n")
    [ "src/A.vb", "Class A\n" + String.concat "" ms + "End Class\n" ]

/// Two VB methods that share a run, each with its own lines around it.
let private sharedVbRun after =
    let run source =
        [ $"Dim parts = {source}.Split(\",\"c, Options.Trim)"
          "Dim total = Sum(parts, Culture.Invariant, Mode.Strict)"
          "Log.Write(\"total\", total, parts.Length, Level.Info)"
          "Audit.Record(total, Clock.Now, User.Current, Level.Info)" ]
    inVb [ "One", "text As String, k As Integer", [ "Open(k)" ] @ run "text" @ [ after "k" ]
           "Two", "order As Order, b As Boolean", [ "If b Then Halt()" ] @ run "order.Lines.First" @ [ after "b"; "Close(b, 3)" ] ]

let private hasPatternStarting (prefix: string) (found: string list) =
    Check.isTrue (found |> List.exists (fun p -> p.StartsWith prefix)) (String.concat "\n" found)

/// Two C# methods of class A that share a run and go on differently after it.
let private sharedRun after =
    let run source =
        $"var parts = {source}.Split(',', Options.Trim);\n        var total = Sum(parts, Culture.Invariant, Mode.Strict);\n        Log.Write(\"total\", total, parts.Length, Level.Info);\n        Audit.Record(total, Clock.Now, User.Current, Level.Info);\n        "
    inCs [ "One", "string text, int k", "Open(k);\n        " + run "text" + after "k"
           "Two", "Order order, bool b", "if (b) Stop();\n        " + run "order.Lines.First" + after "b" + "\n        Close(b, 3);" ]

let private startingVar found = found |> List.filter (fun (p: string) -> p.StartsWith "var ")

let private saveAndNotify =
    [ "Repository.Save"; "Queue.Notify"; "Dispatch.Update" ]
    |> List.map (fun call -> $"{call}(k, Clock.Now, User.Current, Level.Info);")
    |> String.concat "\n"

/// A C# method of k, its body lead and then group over and over, and its
/// source. Its term copies one parsed copy's, as long bodies take long to parse.
let private copies (lead: string) (group: string) times =
    let header = "class A\n{\n    void M(int k)\n    {\n"
    let footer = "    }\n}\n"
    let parsed = (unitNamed "M" (csharp (header + lead + group + footer))).Term.Value
    let ends = Terms.ends parsed
    // the body's root, its block, and the block's statements
    let statements = [ let mutable k = 2 in while k < parsed.Labels.Length do yield k; k <- ends[k] ]
    let firstOfGroup = header.Length + lead.Length
    let leading, grouped = statements |> List.partition (fun k -> parsed.Starts[k] < firstOfGroup)
    let nodes =
        [| yield struct (0, 0)
           yield struct (1, 0)
           for k in leading do for i in k .. ends[k] - 1 do yield struct (i, 0)
           for copy in 0 .. times - 1 do
               for k in grouped do for i in k .. ends[k] - 1 do yield struct (i, copy * group.Length) |]
    let term =
        { parsed with
            Labels = nodes |> Array.map (fun (struct (i, _)) -> parsed.Labels[i])
            Children = nodes |> Array.mapi (fun n (struct (i, _)) -> if n = 1 then leading.Length + times * grouped.Length else parsed.Children[i])
            Flags = nodes |> Array.map (fun (struct (i, _)) -> parsed.Flags[i])
            Starts = nodes |> Array.map (fun (struct (i, shift)) -> parsed.Starts[i] + shift)
            Lengths = nodes |> Array.map (fun (struct (i, _)) -> parsed.Lengths[i])
            Folded = nodes |> Array.map (fun (struct (i, _)) -> parsed.Folded[i])
            Echoes = [||] }
    term, header + lead + String.replicate times group + footer

/// The shared runs of two methods made by copies, only the search timed.
let private runsOfCopies (a: Term * string) (b: Term * string) =
    let place path (_, source: string) = { Path = path; Name = path; Line = 1; Column = 1; EndLine = source.Split('\n').Length; EndColumn = 1 }
    let lines (_, source: string) = [ { FromLine = 1; ToLine = source.Split('\n').Length } ]
    let seed: StatementRuns.Seed = { A = place "A.cs" a; ALines = lines a; B = place "B.cs" b; BLines = lines b }
    let units = [| place "A.cs" a, fst a; place "B.cs" b, fst b |]
    let read path = snd (if path = "A.cs" then a else b)
    let search: Abstractions.Search =
        { MinSize = Abstractions.minSize; MaxArity = Abstractions.maxArity; MinUses = Abstractions.minUses; MaxResults = Abstractions.maxResults
          Gaps = { MaxGap = Abstractions.maxGap; MinMatched = Abstractions.minMatched; MinDensity = Abstractions.minMatchDensity } }
    let clock = System.Diagnostics.Stopwatch.StartNew ()
    let found = Abstractions.opportunities search [ seed ] units read (fun _ -> Braces)
    found.Runs, clock.Elapsed.TotalSeconds

[<Tests>]
let tests =
    testList "abstractions" [
        test "saving is what the uses save, less choosing the new method and its definition" {
            Check.equal (Abstractions.saving 40.0 1024L 2.0 1 4) 80.0 "4 × (40 − log2 (1024 / 4)) − (40 + 4 × 2)"
            Check.isLessThan (Abstractions.saving 10.0 1024L 2.0 4 2) 0.0 "two small uses don't pay"
        }
        test "the thresholds default and check their values" {
            Check.equal
                (Map.find "abstractions" Thresholds.defaults)
                (Map [ "max-arity", 4.0; "max-results", 50.0; "min-size", 8.0; "min-uses", 2.0 ])
                ""
            Check.isEmpty
                (Thresholds.problems (Map [ "abstractions", Map [ "min-size", 12.0; "max-arity", 3.0; "min-uses", 3.0; "max-results", 10.0 ] ]))
                ""
            Check.equal (Thresholds.problems (limit "abstractions" "min-size" 2.5)) [ "abstractions.min-size should be a whole number" ] ""
            Check.equal (Thresholds.problems (limit "abstractions" "min-uses" 1.0)) [ "abstractions.min-uses should be a whole number of at least 2" ] ""
            Check.equal (Thresholds.problems (limit "abstractions" "max-results" 0.0)) [ "abstractions.max-results should be a whole number above 0" ] ""
        }
        test "a shape shared across files is found, tests aside" {
            let files =
                [ "src/A.cs", cs "A" [ "One", "Order m, int k", "m.Status = Compute(m.Lines[k], Ready.Now) + Format(\"system\", k);"
                                       "Two", "Customer c, int j", "c.Status = Compute(c.Lines[j], Ready.Now) + Format(\"system\", j);" ]
                  "src/B.cs", cs "B" [ "Three", "Invoice inv, int q", "inv.Status = Compute(inv.Lines[q], Ready.Now) + Format(\"system\", q);" ]
                  "tests/C.cs", cs "C" [ "Four", "Invoice inv, int q", "inv.Status = Compute(inv.Lines[q], Ready.Now) + Format(\"system\", q);" ] ]
            let a = one (search Map.empty files)
            Check.equal a.Pattern "?a.Status = Compute(?a.Lines[?b], Ready.Now) + Format(\"system\", ?b);" "the same pair of locals is one variable"
            Check.equal (a.Uses, a.Arity) (3, 2) "the copy in tests is left out"
            Check.equal (a.Sites |> List.map (fun p -> p.Path, p.Name)) [ "src/A.cs", "A.One"; "src/A.cs", "A.Two"; "src/B.cs", "B.Three" ] ""
            Check.isGreaterThan a.Saving 0 ""
        }
        test "they go by the project's limits" {
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});" ]
            Check.isNonEmpty (search Map.empty files) "by default"
            Check.isEmpty (search (limit "abstractions" "min-size" 40.0) files) "too small"
            Check.isEmpty (search (limit "abstractions" "max-arity" 1.0) files) "too many parameters"
            Check.isNonEmpty (search (limit "abstractions" "min-uses" 3.0) files) "used three times"
            Check.isEmpty (search (limit "abstractions" "min-uses" 4.0) files) "too few uses"
        }
        test "they keep at most max-results" {
            let files =
                inCs [ for i in 1 .. 3 do
                           $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});"
                           $"N{i}", "Invoice v", $"foreach (var x in Store.Default.Orders) {{ x.Save(Store.Default, x.Id + {i}, v.Total); }}" ]
            Check.isGreaterThan (search Map.empty files).Length 1 "by default"
            Check.equal (search (limit "abstractions" "max-results" 1.0) files).Length 1 ""
        }
        test "a local the pattern declares is not a parameter" {
            let files =
                inCs [ for v, n in [ "x", 1; "y", 2; "z", 3 ] -> $"M{n}", "", $"foreach (var {v} in Store.Default.Orders) {{ {v}.Save(Store.Default, {v}.Id + {n}); }}" ]
            match search Map.empty files with
            | top :: _ ->
                Check.equal top.Pattern "foreach (var ?a in Store.Default.Orders) { ?a.Save(Store.Default, ?a.Id + ?b); }" ""
                Check.equal top.Arity 1 "only the number is a parameter"
            | [] -> failtest "expected one"
        }
        test "a parameter never stands for a name, a type or something written to" {
            let files =
                inCs [ "M1", "Order o", "o.Total = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                       "M2", "Order o", "o.Count = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                       "M3", "Order o", "o.Weight = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                       "M4", "Order o", "Total(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));"
                       "M5", "Order o", "Count(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));"
                       "M6", "Order o", "Weight(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));" ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "?a.?" || p.Contains ".?" || p.StartsWith "?a =" || p.Contains "?a(") p
        }
        test "parentheses and this. are seen through" {
            let files =
                [ "src/A.cs",
                  "class A\n{\n    int rate;\n"
                  + "    int M1(Order o) { return (o.Total * this.rate) + Fee(o.Lines, Region.Default); }\n"
                  + "    int M2(Order p) { return p.Total * rate + Fee(p.Lines, Region.Default); }\n"
                  + "    int M3(Order q) { return (q.Total * (rate)) + Fee(q.Lines, Region.Default); }\n}\n" ]
            match search Map.empty files with
            | a :: _ -> Check.equal (a.Uses, a.Arity) (3, 1) a.Pattern
            | [] -> failtest "expected one"
        }
        test "a parameter never uses a local the pattern declares" {
            let files =
                inCs [ "M1", "Order o", "Save(o.Lines.Where(x => x.Total > Limits.Default).Select(x => x.Price).ToList());"
                       "M2", "Order o", "Save(o.Lines.Where(y => y.Total > Limits.Default).Select(y => y.Weight * 2).ToList());"
                       "M3", "Order o", "Save(o.Lines.Where(z => z.Total > Limits.Default).Select(z => Tax(z)).ToList());" ]
            let found = patterns Map.empty files
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (System.Text.RegularExpressions.Regex.IsMatch (p, @"=> \?[a-z]\)")) p
        }
        test "a pattern holding a chosen one, or inside it, drops out" {
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Format(Kind.Info, Clock.Now, {i}), Level.High, Target.Console);" ]
            let a = one (search Map.empty files)
            Check.equal a.Uses 3 a.Pattern
        }
        test "a pattern reads on one line, as continued code does" {
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "Builder b", $"b\n            .Append(Header.Text) // the \"title\"\n            .Append(\n                Footer.Text /* end */)\n            .Append(\n                {i});" ]
            Check.contains (patterns Map.empty files) "?a.Append(Header.Text).Append(Footer.Text).Append(?b);" ""
        }
        test "F#: a shape shared across functions is found, its locals as parameters" {
            let files =
                inFs [ "let one (m: Order) k =\n    m.Status <- compute (m.Lines.[k]) Ready.Now + format \"system\" k\n\n"
                       "let two (c: Customer) j =\n    c.Status <- compute (c.Lines.[j]) Ready.Now + format \"system\" j\n\n"
                       "let three (inv: Invoice) q =\n    inv.Status <- compute (inv.Lines.[q]) Ready.Now + format \"system\" q\n" ]
            let a = one (search Map.empty files)
            Check.isTrue (a.Pattern.EndsWith "compute (?a.Lines.[?b]) Ready.Now + format \"system\" ?b") a.Pattern
            Check.equal (a.Uses, a.Arity) (3, 2) ""
        }
        test "F#: a pipe reads as the call it makes, and a lambda's parameter is declared" {
            let files =
                inFs [ "let a1 xs = xs |> List.map (fun x -> x.Name.Trim ()) |> String.concat \", \" |> printfn \"%s\"\n"
                       "let a2 ys = ys |> List.map (fun y -> y.Name.Trim ()) |> String.concat \", \" |> printfn \"%s\"\n"
                       "let a3 zs = printfn \"%s\" (String.concat \", \" (List.map (fun z -> z.Name.Trim ()) zs))\n" ]
            let a = one (search Map.empty files)
            Check.equal (a.Uses, a.Arity) (3, 1) a.Pattern
            Check.stringContains a.Pattern "(fun ?b -> ?b.Name.Trim ())" ""
        }
        test "F#: an operator and its operands are one node, so a chain of them is no pattern" {
            let files =
                inFs [ for i in 1 .. 6 -> $"let f{i} a b c d = a + b + c + d + {i}\n" ]
            Check.isEmpty (search Map.empty files) ""
        }
        test "a parameter as deep as a generated chain is checked without running out of stack" {
            let chain = String.concat " + " (List.replicate 30000 "k")
            let files =
                inCs [ for n in 1 .. 3 -> $"M{n}", "int k", $"foreach (var x in Store.Default.Orders) {{ x.Save(Store.Default, ({chain}) * {n}); }}" ]
            Check.isNonEmpty (search Map.empty files) ""
        }
        test "code declaring a local the rest of the method uses is not pulled out" {
            let files =
                inCs [ for n in 1 .. 3 -> $"M{n}", "", $"if (!int.TryParse(Settings.Default.Read(Section.Main, Kind.Port, {n}), out var value)) {{ Fail(); }} Use(value);" ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "out var") p
        }
        test "only the uses that can be pulled out are counted" {
            let target = "Store.Default.Orders[Index.First].Lines[Index.Last]"
            let files =
                inCs [ "M1", "", $"Use({target});"; "M2", "", $"{target} = Make();"; "M3", "", $"Bump(ref {target});" ]
            for a in search Map.empty files do
                Check.isFalse (a.Pattern = target) "one read, two writes"
        }
        test "a pattern of locals and operators alone is found" {
            let formula = "(a * b + c * d) * (a - b) / (c + d) - a * c"
            let files =
                inCs [ for m in [ "Use"; "Save"; "Print"; "Show" ] -> m + "It", "int a, int b, int c, int d", $"{m}({formula});" ]
            let a = one (search Map.empty files)
            Check.equal (a.Pattern, a.Uses) ("(?a * ?b + ?c * ?d) * (?a - ?b) / (?c + ?d) - ?a * ?c", 4) ""
        }
        test "code a chosen pattern holds whole is taken up with it" {
            let inner n = $"Format(Kind.Info, Clock.Now, Level.{n}, Target.Console, Mode.Plain)"
            let high = inner "High"
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Wrap(Header.Default, {high}), Channel.Main, Retry.Never, {i});"
                       for i, l in [ 4, "Low"; 5, "Mid" ] -> $"M{i}", "", $"Show({inner l}, Clock.Now);" ]
            for a in search Map.empty files do
                Check.isLessThan a.Uses 4 a.Pattern
        }
        test "a pattern reads its literals as written" {
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "", $"Emit(Format('\"', \"http://host\", Kind.Info, {i}), Level.High, Target.Console);" ]
            Check.contains (patterns Map.empty files) "Emit(Format('\"', \"http://host\", Kind.Info, ?a), Level.High, Target.Console);" ""
        }
        test "F#: decimal literals differ by their value" {
            let files =
                inFs [ for i in 1 .. 3 -> $"let f{i} (m: Order) = m.Status <- compute (m.Lines.[0]) Ready.Now + charge \"system\" {i}.5m\n" ]
            let a = one (search Map.empty files)
            Check.equal a.Arity 2 a.Pattern
        }
        test "F#: a property's setter is searched as well as its getter" {
            let files =
                inFs [ for t in [ "A"; "B"; "C" ] ->
                           $"type {t} () =\n    member this.Status\n        with get () = 0\n        and set (v: int) = Store.Default.Write (Kind.Info, Clock.Now, compute (v + 1) Ready.Now, Target.Console, format \"system\" v)\n\n" ]
            let a = one (search Map.empty files)
            Check.equal a.Uses 3 a.Pattern
        }
        test "F#: an assignment to a local is not pulled out" {
            let files =
                inFs [ for f, rest in [ "one", "total"; "two", "total + 1"; "three", "string total" ] ->
                           $"let {f} (m: Order) k =\n    let mutable total = 0\n    total <- total + compute (m.Lines.[k]) Ready.Now + format \"system\" k\n    {rest}\n\n" ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "total <-" && not (p.Contains "let mutable")) p
        }
        test "C#: the targets of a deconstruction are not parameters" {
            let files =
                inCs [ for n in 1 .. 3 -> $"M{n}", "int k", "int lo = 0, hi = 0; (lo, hi) = Split(Store.Default.Range(Section.Main, k), Mode.Plain, Kind.Info); Use(lo, hi);" ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "(?a, ?b) =" || p.Contains "(?b, ?c) =") p
        }
        test "a use whose parameter needs a local the pattern declares is not counted" {
            let body arg = $"foreach (var x in Store.Default.Orders.Open.Today) {{ x.Save({arg}); }}"
            let files =
                inCs [ for i, arg in [ 1, "Level.High"; 2, "Level.Low"; 3, "Level.Mid"; 4, "x.Id"; 5, "Level.Top" ] -> $"M{i}", "", body arg ]
            let a = one (search Map.empty files |> List.filter (fun a -> a.Pattern.StartsWith "foreach"))
            Check.equal a.Uses 4 a.Pattern
            Check.isFalse (a.Sites |> List.exists (fun s -> s.Name = "A.M4")) "M4 passes x.Id"
        }
        test "matches of one pattern that overlap are counted once" {
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "Builder b", $"Emit(b.Append(Header{i}.Text, Kind.Info).Append(Body{i}.Text, Kind.Info).Append(Footer{i}.Text, Kind.Info).Append(Line{i}.End, Kind.Info));" ]
            for a in search Map.empty files do
                let appends = System.Text.RegularExpressions.Regex.Matches(a.Pattern, @"\.Append\(").Count
                Check.isTrue (a.Uses <= 3 * (4 / appends)) $"{a.Pattern}: {a.Uses} uses"
        }
        test "a pattern is listed only where its uses are" {
            let inner n = $"Format(Kind.Info, Clock.Now, Level.{n}, Target.Console, Mode.Plain)"
            let high = inner "High"
            let files =
                inCs [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Wrap(Header.Default, {high}), Channel.Main, Retry.Never, {i});"
                       for i, l in [ 4, "High"; 5, "Low" ] -> $"M{i}", "", $"string s = {inner l}; Use(s);" ]
            let a = one (search Map.empty files |> List.filter (fun a -> a.Pattern.StartsWith "Format"))
            Check.equal (a.Uses, a.Sites |> List.map _.Name) (2, [ "A.M4"; "A.M5" ]) a.Pattern
        }
        test "F#: a list comprehension doesn't hide the code around it" {
            let files =
                inFs [ for f in [ "one"; "two"; "three" ] ->
                           $"let {f} (xs: Order list) =\n    [ for x in xs -> x.Name.Trim () ] |> List.filter (fun n -> n.Length > 0) |> String.concat \", \" |> printfn \"%%s\"\n\n" ]
            Check.isNonEmpty (search Map.empty files) ""
        }
        test "copies are paired however many unlike ones sort between them" {
            // each copy's condition is shared by ten that call something else,
            // which no pattern can span with it, and which sort right after it
            let body condition call = $"if (Level == {condition}) {{ {call}(Store.Default.Orders, Format(\"system\", Ready.Now), Kind.Info); }}"
            let methods =
                [ for c in 1 .. 3 -> $"M{c}", "", body c "Log.Write"
                  for i in 0 .. 29 -> $"N{i}", "", body (i % 3 + 1) $"Other{i}" ]
            let found = patterns Map.empty (inCs methods)
            hasPatternStarting "if (Level == ?a) { Log.Write(" found
        }
        test "locals are alike wherever no variable may stand" {
            // each loop names its variable differently, and loops over other calls sort among them
            let loop i name call = $"foreach (var {name} in Store.Default.Orders{i}) {{ {call}({name}.Id, Format(\"system\", Ready.Now), Kind.Info); }}"
            let methods =
                [ for i, name in List.indexed [ "first"; "second"; "third" ] -> $"M{i}", "", loop i name "Log.Write"
                  for i in 0 .. 29 -> $"N{i}", "", loop (i % 3) "x" $"Other{i}" ]
            let found = patterns Map.empty (inCs methods)
            hasPatternStarting "foreach (var ?a in ?b) { Log.Write(" found
        }
        test "a use whose code can't stand where a variable does is no use" {
            // a block body is no value: a pattern whose lambda body is a variable can't take one
            let call i body = $"E{i}", "", $"Run(Store.Default.Orders.Where(x => {body}), Format(\"system\", Ready.Now), Kind.Info);"
            let methods =
                [ call 0 "Ready.Now"; call 1 "Ready.Later"; call 2 "Ready.Never"
                  call 3 "{ return Ready.Soon; }"; call 4 "{ return Ready.Late; }" ]
            let found = search Map.empty (inCs methods) |> List.filter (fun a -> a.Pattern.StartsWith "Run(")
            let expressions, blocks = [ "A.E0"; "A.E1"; "A.E2" ], [ "A.E3"; "A.E4" ]
            Check.isTrue (found |> List.exists (fun a -> a.Sites |> List.map _.Name = expressions)) $"%A{found}"
            for a in found do
                let sites = a.Sites |> List.map _.Name
                Check.isTrue (sites |> List.forall (fun s -> List.contains s expressions) || sites |> List.forall (fun s -> List.contains s blocks)) a.Pattern
        }
        test "test code is searched only when copies in it are looked for" {
            let methods = [ for i in 1 .. 3 -> $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});" ]
            let files = [ "tests/A.cs", cs "A" methods ]
            let run inTests = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = inTests }
            Check.equal (run false).Abstractions (Some []) "off"
            let r = run true
            Check.isNonEmpty (r.Abstractions |> Option.defaultValue []) "on"
            Check.stringContains (Report.render r 25) "A.M1 (tests/A.cs:3) (test)" "Markdown"
            let doc = json r
            let site = doc.RootElement.GetProperty("abstractions").[0].GetProperty("sites").[0]
            Check.isTrue (site.GetProperty("test").GetBoolean ()) "JSON"
        }
        test "F#: Expecto tests are searched when test code is" {
            let case i = $"        test \"case {i}\" {{\n            match Search.run Map.empty {i} with\n            | [ a ] -> Check.equal a.Name \"n{i}\" \"\"\n            | found -> failtestf \"expected one, found %%A\" (found |> List.map _.Pattern)\n        }}\n"
            let source = "module T\n\nopen Expecto\n\n[<Tests>]\nlet tests =\n    testList \"t\" [\n" + String.concat "" [ for i in 1 .. 3 -> case i ] + "    ]\n"
            let r = Core.analyzeFiles [ "tests/T.fs", source ] { Core.defaultOptions with IncludeTests = true }
            let found = r.Abstractions |> Option.defaultValue [] |> List.map _.Pattern
            Check.isTrue (found |> List.exists (fun p -> p.Contains "failtestf")) $"%A{found}"
        }
        test "F#: a let! stays inside its computation expression" {
            let files =
                inFs [ for f, builder in [ "one", "async"; "two", "task"; "three", "backgroundTask" ] ->
                           $"let {f} () =\n    {builder} {{\n        let! x = Store.load \"{f}\"\n        Log.write (\"system\", x.Trim (), Ready.Now, Level.High)\n    }}\n\n" ]
            let found = patterns Map.empty files
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (p.StartsWith "let!") p
        }
        test "terms are dropped once searched, and not kept when the search is off" {
            for on in [ true; false ] do
                let r = Core.analyzeFiles (inCs [ "M", "", "Use(1);" ]) { Core.defaultOptions with Abstractions = on }
                for f in r.Files do
                    for fn in f.Functions do
                        Check.isNone fn.Term $"abstractions {on}"
        }
        test "a file changed since it was read doesn't fail the run" {
            let source = cs "A" [ for i in 1 .. 3 -> $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});" ]
            let reads = ref 0
            let read () =
                reads.Value <- reads.Value + 1
                if reads.Value = 1 then source else ""
            let r = Core.analyzeLoaded [ "src/A.cs", read ] Core.defaultOptions
            Check.isNonEmpty (r.Abstractions |> Option.defaultValue []) ""
        }
        test "they are looked for by default, and skipped on request" {
            let on = analyzed true
            Check.equal on.Abstractions (Some []) ""
            Check.equal on.Summary.Abstractions (Some 0) ""
            let off = analyzed false
            Check.isNone off.Abstractions ""
            Check.isNone off.Summary.Abstractions ""
        }
        test "Markdown has a section" {
            let md = Report.render (analyzed true) 25
            Check.stringContains md "## Abstraction opportunities\n\n" ""
            Check.stringContains md "patterns of at least 8 nodes with at most 4 parameters, used at least 2 times." ""
            Check.stringContains md "| Abstraction opportunities | 0 |" ""
            Check.stringContains md "times.\n\n_none_\n" ""
        }
        test "Markdown says when they were skipped" {
            let md = Report.render (analyzed false) 25
            Check.stringContains md "Not looked for (`--no-abstractions`)." ""
            Check.stringContains md "| Abstraction opportunities | skipped |" ""
        }
        test "Markdown lists the top ones and where they are used" {
            let md = Report.renderAbstractions (withFound [ found; { found with Pattern = "Other(?a)" } ]) 1
            Check.stringContains md "| 8 | 3 | 1 | `Guard(?a, nameof(?a))` | A.M (src/A.cs:1), A.N (src/A.cs:5), A.O (src/A.cs:9) and 1 more |" ""
            Check.isFalse (md.Contains "Other(?a)") "past the top"
            Check.stringContains md "1 more in the JSON output." ""
        }
        test "Markdown keeps a backtick or a bar inside the pattern" {
            let md = Report.renderAbstractions (withFound [ { found with Pattern = "Log($\"`{?a}`\" | ?b)" } ]) 25
            Check.stringContains md "| ``Log($\"`{?a}`\" \\| ?b)`` |" ""
        }
        test "JSON lists them, and null when skipped" {
            use doc = json (withFound [ found ])
            let root = doc.RootElement
            let a = root.GetProperty("abstractions").[0]
            Check.equal [ for p in a.EnumerateObject () -> p.Name ] [ "pattern"; "size"; "arity"; "uses"; "saving"; "sites" ] ""
            Check.equal (a.GetProperty("pattern").GetString ()) found.Pattern ""
            Check.equal (a.GetProperty("saving").GetInt32 ()) 8 ""
            Check.equal [ for p in a.GetProperty("sites").[0].EnumerateObject () -> p.Name ] [ "path"; "name"; "line"; "end_line"; "test" ] ""
            Check.equal (a.GetProperty("sites").GetArrayLength ()) 4 "every site"
            let limits = root.GetProperty("thresholds").GetProperty "abstractions"
            Check.equal (limits.GetProperty("min_size").GetDouble (), limits.GetProperty("max_arity").GetDouble ()) (8.0, 4.0) ""
            use off = json (analyzed false)
            Check.equal (off.RootElement.GetProperty("abstractions").ValueKind) JsonValueKind.Null ""
            Check.equal (off.RootElement.GetProperty("summary").GetProperty("abstractions").ValueKind) JsonValueKind.Null ""
            use none = json (analyzed true)
            Check.equal (none.RootElement.GetProperty("summary").GetProperty("abstractions").GetInt32 ()) 0 ""
        }
        test "HTML has a section, its patterns escaped" {
            let page = Html.render (withFound [ { found with Pattern = "Is<?a>(\"x\")" } ]) 25
            Check.stringContains page "<section id=\"abstractions\">" ""
            Check.stringContains page "Is&lt;?a&gt;(&quot;x&quot;)" ""
            Check.stringContains (Html.render (analyzed false) 25) "Not looked for (<code>--no-abstractions</code>)." ""
        }
        test "--no-abstractions turns them off" {
            use tree = new TempTree (files)
            let abstractions args =
                use doc = JsonDocument.Parse (Program.run ([ tree.Root; "--no-git"; "--format"; "json" ] @ args)).Out.Value
                doc.RootElement.GetProperty("abstractions").ValueKind
            Check.equal (abstractions []) JsonValueKind.Array "on by default"
            Check.equal (abstractions [ "--no-abstractions" ]) JsonValueKind.Null ""
        }
        test "a longer match writing to a parameter does not hide a separate movable run" {
            let writes =
                [ "Compute"; "Adjust"; "Change"; "Reset" ]
                |> List.map (fun call -> $"k = {call}(k, Clock.Now, User.Current, Level.Info);")
                |> String.concat "\n"
            let method boundary = $"{writes}\n{boundary}(k);\n{saveAndNotify}"
            let files = inCs [ "One", "int k", method "FirstBoundary"; "Two", "int k", method "SecondBoundary" ]
            let r = Core.analyzeFiles files Core.defaultOptions
            Check.isNonEmpty r.Clones "the entire copy is still detected"
            hasPatternStarting "Repository.Save" (r.SharedRuns.Value |> List.map _.Pattern)
        }
        test "a trailing C# block is a separate scope, even after a single statement" {
            let nested = $"{{ Log.Write(k, Clock.Now, User.Current, Level.Info);\n{{\n{saveAndNotify}\n}}\n}}"
            let found = runPatterns (inCs [ "One", "int k", "Start(k);\n" + nested; "Two", "int k", "Stop(k);\n" + nested ])
            hasPatternStarting "Repository.Save" found
            for p in found do Check.isFalse (p.Contains "Log.Write") p
        }
        test "a local function separates runs and its source never leaks into the pattern" {
            let method name = $"Log.Write(k, Clock.Now, User.Current, Level.Info);\nint {name}() => 123;\n{saveAndNotify}"
            let found = runPatterns (inCs [ "One", "int k", method "OnlyInOne"; "Two", "int k", method "OnlyInTwo" ])
            hasPatternStarting "Repository.Save" found
            for p in found do Check.isFalse (p.Contains "OnlyIn" || p.Contains "Log.Write") p
        }
        test "repeated bodies seed runs without clone or near-duplicate matches" {
            let files = inCs [ for name in [ "One"; "Two"; "Three" ] -> name, "int k", saveAndNotify ]
            let limits = Map [ "clones", Map [ "min-shared-windows", 1000.0 ]; "duplicates", Map [ "min-tokens", 1000.0 ] ]
            let options = { Core.defaultOptions with Thresholds = limits }
            let r = Core.analyzeFiles files options
            Check.isEmpty r.Clones ""
            Check.isEmpty r.Duplicates ""
            Check.equal r.RepeatedBodies.Length 1 ""
            let run = r.SharedRuns.Value |> List.find (fun a -> a.Pattern.StartsWith "Repository.Save")
            Check.equal (run.Uses, run.Sites.Length) (3, 3) "one occurrence per site"
            let off = Core.analyzeFiles files { options with Abstractions = false }
            Check.equal off.RepeatedBodies r.RepeatedBodies "report repetition independently of extraction"
        }
        test "near-duplicates seed runs even when the clone window never matches" {
            let files = inCs [ "One", "int k", "Open(k);\n" + saveAndNotify; "Two", "int k", "Begin(k);\n" + saveAndNotify ]
            let options = { Core.defaultOptions with Thresholds = limit "clones" "min-shared-windows" 1000.0 }
            let r = Core.analyzeFiles files options
            Check.isEmpty r.Clones ""
            Check.isEmpty r.RepeatedBodies ""
            Check.equal r.Duplicates.Length 1 ""
            hasPatternStarting "Repository.Save" (r.SharedRuns.Value |> List.map _.Pattern)
        }
        test "ordered token matches can supply the only shared-run candidate" {
            let files = inCs [ "One", "int k", "Start(k);\n" + saveAndNotify; "Two", "int k", "Begin(k);\n" + saveAndNotify ]
            let limits =
                Map [ "clones", Map [ "min-shared-windows", 1000.0 ]
                      "duplicates", Map [ "max-distance", 0.0; "min-token-overlap", 0.7; "min-ordered-overlap", 0.8 ] ]
            let r = Core.analyzeFiles files { Core.defaultOptions with Thresholds = limits }
            Check.isEmpty r.Clones ""
            Check.isEmpty r.RepeatedBodies ""
            Check.isTrue r.Duplicates.Head.OrderedOverlap.IsSome "ordered verification admitted this pair"
            hasPatternStarting "Repository.Save" (r.SharedRuns.Value |> List.map _.Pattern)
        }
        test "same-line overloads are partners and can seed a shared run independently" {
            let body = saveAndNotify.Replace ("\n", " ")
            let files = [ "A.cs", $"class A {{ void Save(int k) {{ {body} }} void Save(long k) {{ {body} }} }}" ]
            let r = Core.analyzeFiles files Core.defaultOptions
            Check.equal r.Clones.Length 2 "disjoint same-line definitions"
            Check.equal r.Duplicates.Length 1 "no false containment"
            let limits = Map [ "clones", Map [ "min-shared-windows", 1000.0 ]; "duplicates", Map [ "min-tokens", 1000.0 ] ]
            let onlyRepeated = Core.analyzeFiles files { Core.defaultOptions with Thresholds = limits }
            let run = onlyRepeated.SharedRuns.Value |> List.find (fun a -> a.Pattern.StartsWith "Repository.Save")
            Check.equal (run.Uses, run.Sites |> List.distinct |> List.length) (2, 2) "both overloads reach the statement search"
        }
        test "short disposal idioms surface at the defaults" {
            let files =
                [ for i in 1 .. 5 ->
                      $"C{i}.cs", cs $"C{i}" [ "Dispose", "", "Dispose(true);\n        GC.SuppressFinalize(this);" ] ]
            let r = Core.analyzeFiles files Core.defaultOptions
            Check.isEmpty r.Clones "shorter than a clone window"
            Check.isEmpty r.Duplicates "below the near-duplicate threshold"
            let run = one r.SharedRuns.Value
            Check.equal (run.Pattern, run.Uses) ("Dispose(true); GC.SuppressFinalize(this);", 5) ""
        }
        test "a run clone partners share takes the declarations only it uses" {
            let a = sharedRuns (sharedRun (fun x -> $"Done({x});")) |> List.find (fun a -> a.Pattern.StartsWith "var ")
            Check.equal
                a.Pattern
                "var ?a = ?b.Split(',', Options.Trim); var ?c = Sum(?a, Culture.Invariant, Mode.Strict); Log.Write(\"total\", ?c, ?a.Length, Level.Info); Audit.Record(?c, Clock.Now, User.Current, Level.Info); Done(?d);"
                ""
            Check.equal (a.Uses, a.Arity) (2, 2) "the declared locals are no parameters"
        }
        test "a run leaves out a declaration code after it uses" {
            let found = runPatterns (sharedRun (fun x -> if x = "k" then "Done(parts);" else "Stop(b, parts);"))
            Check.isEmpty (found |> List.filter (fun p -> p.Contains ".Split" && p.Contains "Log")) (String.concat "\n" found)
            hasPatternStarting "var ?a = Sum(?b, " found
        }
        test "a run leaves out a declaration a local function captures" {
            let found = runPatterns (sharedRun (fun x -> $"Done({x}, F());\n        int F() {{ return parts.Length; }}"))
            Check.isEmpty (found |> List.filter (fun p -> p.Contains ".Split" && p.Contains "Log")) (String.concat "\n" found)
            hasPatternStarting "var ?a = Sum(?b, " found
        }
        test "a run leaves out constants and using declarations" {
            for keyword in [ "const"; "using" ] do
                let files = sharedRun (fun x -> $"Done({x});") |> List.map (fun (p, text: string) -> p, text.Replace ("var total", keyword + " var total"))
                let found = runPatterns files
                Check.isEmpty (startingVar found) (String.concat "\n" found)
        }
        test "a run keeps nested blocks that declare the same name" {
            let nested = "if (Ready.Now) { var part = Load(Level.Info, Mode.Strict); Keep(part, Clock.Now); }"
            let run = nested + "\n        " + nested.Replace ("Load", "Fetch")
            let files = inCs [ "One", "int k", $"Open(k);\n        {run}\n        Done(k);"; "Two", "bool b", $"if (b) Stop();\n        {run}\n        Close(b, 3);" ]
            let found = runPatterns files
            Check.isTrue (found |> List.exists (fun p -> p.Contains "Load" && p.Contains "Fetch")) (String.concat "\n" found)
        }
        test "a run goes past the clone's lines to a statement that differs at its end" {
            let definition name ps before source after =
                $"let {name} {ps} =\n    {before}\n    let parts = split ',' Options.Trim {source}\n    let total = sum parts Culture.Invariant Mode.Strict\n    log \"total\" total parts Level.Info\n    audit total Clock.Now User.Current Level.Info\n    {after}\n\n"
            hasPatternStarting
                "let ?a = split ',' Options.Trim (?b); let ?c = sum ?a"
                (runPatterns (inFs [ definition "one" "text k" "start k" "text" "finish k"; definition "two" "order b" "stop b 3" "(first order)" "finish b 4" ]))
        }
        test "a run takes a statement that differs on a line of its own" {
            let method call arg before =
                before + $"\n        Log.Write(\"total\", Level.Info, Clock.Now, User.Current, Mode.Strict, Culture.Invariant);\n        Send(\n            Mode.Strict,\n            {arg},\n            Level.Info);\n        Audit.Record(\"total\", Level.Info, Clock.Now, User.Current, Mode.Strict, Culture.Invariant);\n        {call}"
            let found = runPatterns (inCs [ "One", "int k", method "Done(k);" "k" "Open(k);"; "Two", "Order o, bool b", method "Close(b, 3);" "o.Lines.First.Total" "if (b) Stop();" ])
            Check.isTrue (found |> List.exists (fun p -> p.Contains "Log.Write" && p.Contains "Send(Mode.Strict, ?a, Level.Info)" && p.Contains "Audit.Record")) (String.concat "\n" found)
        }
        test "a run stays within the clone's lines when going past them takes too many parameters" {
            let method extra before after =
                before + $"\n        Log.Write(\"total\", Level.Info, Clock.Now, User.Current, Mode.Strict, Culture.Invariant);\n        Audit.Record(\"total\", Level.Info, Clock.Now, User.Current, Mode.Strict, Culture.Invariant);\n        Send({extra});\n        {after}"
            let found = runPatterns (inCs [ "One", "int k", method "1, 2, 3, 4, 5" "Open(k);" "Done(k);"; "Two", "bool b", method "6, 7, 8, 9, 0" "if (b) Stop();" "Close(b, 3);" ])
            Check.isTrue (found |> List.exists (fun p -> p.StartsWith "Log.Write" && p.EndsWith "Culture.Invariant);")) (String.concat "\n" found)
        }
        test "a run leaves out a bare throw, which only its catch can hold" {
            let caught after =
                $"try {{ Open(Ready.Now); }} catch (Failure) {{\n        Log.Write(\"failed\", Level.Error, Clock.Now);\n        Audit.Record(User.Current, Clock.Now, Level.Error, Mode.Strict);\n        throw;\n        }}\n        {after}"
            let found = runPatterns (inCs [ "One", "int k", "Open(k);\n        " + caught "Done(k);"; "Two", "bool b", "if (b) Stop();\n        " + caught "Close(b, 3);" ])
            Check.isTrue (found |> List.exists (fun p -> p.EndsWith "Mode.Strict);")) (String.concat "\n" found)
            Check.isEmpty (found |> List.filter (fun p -> p.EndsWith "throw;")) (String.concat "\n" found)
        }
        test "an F# list's elements are no run" {
            let definition name ps before =
                $"let {name} {ps} =\n    {before}\n    [ row 1 Level.Info Clock.Now Mode.Strict\n      row 2 Level.Error Clock.Now Mode.Strict\n      row 3 Level.Debug Clock.Now Mode.Strict ]\n\n"
            Check.equal (runPatterns (inFs [ definition "one" "k" "start k"; definition "two" "b" "stop b 3 4" ])) [] ""
        }
        test "a run stops at a statement writing to a local from outside it" {
            let files = sharedRun (fun x -> $"Done({x});") |> List.map (fun (p, text: string) -> p, text.Replace("Log.Write(\"total\"", "x = Log.Write(\"total\"").Replace("text, int k", "text, int k, int x").Replace ("bool b)", "bool b, int x)"))
            let found = runPatterns files
            Check.isEmpty (startingVar found) (String.concat "\n" found)
            hasPatternStarting "Audit.Record(?a, Clock.Now, User.Current, Level.Info); Done(?b);" found
        }
        test "an F# run doesn't take a lambda's parameter for the local it writes to" {
            let separate param = $"    consume (fun {param} -> {param} + 1)\n    x <- x + 1\n"
            let together param = $"    if Ready.Now then\n        consume (fun {param} -> {param} + 1)\n        x <- x + 1\n"
            let definition name declaration (statements: string) =
                $"let {name} () =\n    {declaration}\n    Log.Write x\n{statements}    Audit.Record x\n\n"
            for param in [ "x"; "y" ] do
                for written in [ separate; together ] do
                    let files = inFs [ definition "f1" "let mutable x = 0" (written param); definition "f2" "let mutable x, z = 0, 1" (written param) ]
                    let r = Core.analyzeFiles files { Core.defaultOptions with Thresholds = anyCopy }
                    for a in r.SharedRuns.Value do Check.isFalse (a.Pattern.Contains "<-") $"{param}: {a.Pattern}"
        }
        test "a C# lambda's parameter ends with the lambda, in the statement that writes to the local it shadows" {
            let method name ps before param =
                $"    void {name}({ps})\n    {{\n        {before}\n        Log.Write(x, Level.Info, Clock.Now);\n        if (Ready.Now) {{ Consume({param} => {param} + 1); x = x + 1; }}\n        Audit.Record(x, Clock.Now, User.Current);\n    }}\n"
            for param in [ "x"; "y" ] do
                let files = [ "src/A.cs", "class A\n{\n" + method "One" "int x" "Open(x);" param + method "Two" "int x, bool b" "if (b) Stop();" param + "}\n" ]
                for p in runPatterns files do Check.isFalse (p.Contains "if (Ready.Now)") $"{param}: {p}"
        }
        test "F# code holding a local helper is no pattern, and no run crosses the helper" {
            let definition name helper = $"let {name} (a: int) =\n    Log.Write a\n    let helper y = {helper}\n    Audit.Record a\n    Notify.Send a\n\n"
            let r = Core.analyzeFiles (inFs [ definition "g1" "y * 2"; definition "g2" "y + 100" ]) { Core.defaultOptions with Thresholds = anyCopy }
            for a in r.Abstractions.Value @ r.SharedRuns.Value do Check.isFalse (a.Pattern.Contains "helper") a.Pattern
        }
        test "an F# run takes the lets only it uses" {
            let definition name ps source before after =
                $"let {name} {ps} =\n    {before}\n    let parts = split {source} ',' Options.Trim\n    let total = sum parts Culture.Invariant Mode.Strict\n    log \"total\" total parts Level.Info\n    audit total Clock.Now User.Current Level.Info\n    {after}\n\n"
            let files after = inFs [ definition "one" "text k" "text" "start k" (after "k"); definition "two" "order b" "(first order)" "stop b 3" (after "b 4") ]
            hasPatternStarting "let ?a = split (?b) ',' Options.Trim; let ?c = sum ?a" (runPatterns (files (fun x -> $"finish {x}")))
            let used = runPatterns (files (fun x -> if x = "k" then "finish parts k" else "stop b parts 4"))
            Check.isEmpty (used |> List.filter (fun p -> p.StartsWith "let ?a = split")) (String.concat "\n" used)
        }
        test "VB: a shape shared across methods is found, names in any case, its locals as parameters" {
            let files =
                inVb [ "One", "m As Order, k As Integer", [ "m.Status = Compute(m.Lines(k), Ready.Now) + Format(\"system\", k)" ]
                       "Two", "c As Customer, j As Integer", [ "C.status = compute(c.Lines(J), Me.Ready.Now) + Format(\"system\", (j))" ]
                       "Three", "inv As Invoice, q As Integer", [ "inv.Status = Compute(inv.Lines(q), READY.Now) + Format(\"system\", q)" ] ]
            let a = one (search Map.empty files)
            Check.equal (a.Pattern, a.Uses, a.Arity) ("?a.Status = Compute(?a.Lines(?b), Ready.Now) + Format(\"system\", ?b)", 3, 2) ""
        }
        test "VB: a pattern reads on one line, its comments dropped and its statements parted" {
            let files =
                inVb [ for i, v in [ 1, "x"; 2, "y"; 3, "z" ] ->
                           $"M{i}", "",
                           [ $"For Each {v} In Store.Default.Orders ' the \"open\" ones"
                             $"    {v}.Save(\"C:\\\", _"
                             $"        {v}.Id + {i}) ' don't wait"
                             "    REM then say so"
                             $"    Log.Write({v}.Id, Level.Info)"
                             "Next" ] ]
            let a = one (search Map.empty files)
            Check.equal a.Pattern "For Each ?a In Store.Default.Orders ?a.Save(\"C:\\\", ?a.Id + ?b) : Log.Write(?a.Id, Level.Info) Next" ""
            Check.equal a.Arity 1 "the loop's variable is its own"
        }
        test "VB: a member initialized on a line of its own keeps its space" {
            let files = inVb [ for i in 1 .. 3 -> $"M{i}", "", [ "Show(New Border With {"; "    .Name = \"Back\","; $"    .Width = Scale({i}, Level.Info)}})" ] ]
            Check.equal (one (search Map.empty files)).Pattern "Show(New Border With { .Name = \"Back\", .Width = Scale(?a, Level.Info)})" ""
        }
        test "VB: an array or list in a variable can be passed, a method can't" {
            let files =
                inVb [ for i in 1 .. 3 -> $"M{i}", $"a{i}() As Integer, k As Integer", [ $"Use(a{i}(k) * Rates.Current + Compute(k, Ready.Now), Level.Info)" ] ]
            Check.equal (one (search Map.empty files)).Pattern "Use(?a(?b) * Rates.Current + Compute(?b, Ready.Now), Level.Info)" ""
            let called = inVb [ for i in 1 .. 3 -> $"M{i}", "k As Integer", [ $"Use(Method{i}(k) * Rates.Current + Compute(k, Ready.Now), Level.Info)" ] ]
            for p in patterns Map.empty called do
                Check.isFalse (p.Contains "Use(?a(") p
        }
        test "VB: what a call writes to is no parameter" {
            let call name = [ for i in 1 .. 3 -> $"M{i}", "", [ "Dim n = 0"; $"If {name}(Settings.Default.Read(Section.Main, Kind.Port, {i}), n) Then Fail(Level.Error)"; "Use(n)" ] ]
            let whole name extra =
                patterns Map.empty (inVb (call name @ extra)) |> List.filter (fun p -> p.StartsWith "If ")
            Check.isNonEmpty (whole "Check" []) "ByVal, as far as the file says"
            Check.isEmpty (whole "Integer.TryParse" []) "a Try method's last argument"
            Check.isEmpty (whole "Check" [ "Check", "s As String, ByRef result As Integer", [ "result = 1" ] ]) "ByRef in the file"
        }
        test "VB: a Try method's last argument is written to only when shaped like its result" {
            let call value = [ for i in 1 .. 3 -> $"M{i}", "k As Integer", [ value; $"If Cache.Items.TryAdd(Settings.Default.Read(Section.Main, Kind.Port, {i}), n) Then Fail(Level.Error)"; "Use(n)" ] ]
            let whole value = patterns Map.empty (inVb (call value)) |> List.filter (fun p -> p.StartsWith "If ")
            Check.isEmpty (whole "Dim n As Integer") "declared bare"
            Check.isNonEmpty (whole "Dim n = Compute(k)") "computed first"
            Check.isNonEmpty (whole "Dim n = 0 : Log(n)") "read first"
        }
        test "VB: a Try method's last argument is written to when it is the enclosing method's ByRef parameter" {
            let call = [ for i in 1 .. 3 -> $"M{i}", "ByRef n As Integer", [ $"If Cache.Items.TryAdd(Settings.Default.Read(Section.Main, Kind.Port, {i}), n) Then Fail(Level.Error)"; "Use(n)" ] ]
            Check.isEmpty (patterns Map.empty (inVb call) |> List.filter (fun p -> p.StartsWith "If ")) ""
        }
        test "VB: ByRef parameters count only in an overload that takes as many arguments" {
            let call = [ for i in 1 .. 3 -> $"M{i}", "", [ "Dim n = 0"; $"If Check(Settings.Default.Read(Section.Main, Kind.Port, {i}), n, Level.Info) Then Fail(Level.Error)"; "Use(n)" ] ]
            let overloads =
                [ "Check", "s As String, ByRef result As Integer", [ "result = 1" ]
                  "Check", "s As String, result As Integer, level As Level", [ "Log(result)" ] ]
            Check.isNonEmpty (patterns Map.empty (inVb (call @ overloads)) |> List.filter (fun p -> p.StartsWith "If ")) "the three-argument overload is ByVal"
        }
        test "VB: a ParamArray needs no argument, so a call without one still writes ByRef" {
            let call = [ for i in 1 .. 3 -> $"M{i}", "", [ "Dim n = 0"; $"If Check(n) Then Fail(Settings.Default.Read(Section.Main, Kind.Port, {i}), Level.Error)"; "Use(n)" ] ]
            let check = [ "Check", "ByRef result As Integer, ParamArray flags() As String", [ "result = 1" ] ]
            Check.isEmpty (patterns Map.empty (inVb (call @ check)) |> List.filter (fun p -> p.StartsWith "If ")) ""
        }
        test "VB: a member of a With's target stays in the With" {
            let files =
                inVb [ for i in 1 .. 3 ->
                           $"M{i}", "o As Order",
                           [ "With o"
                             $"    .Total = Compute(.Lines, Rates.Current, Rounding.Bankers) + .Part{i}"
                             "    .Saved = Store.Default.Write(.Total, Clock.Now, Level.Info)"
                             "End With" ] ]
            for p in patterns Map.empty files do
                Check.isTrue (p.StartsWith "With " || not (p.Contains " ." || p.StartsWith "." || p.Contains "(.")) p
            let same = files |> List.map (fun (path, text) -> path, text.Replace("Part2", "Part1").Replace ("Part3", "Part1"))
            let a = one (search Map.empty same)
            Check.isTrue (a.Pattern.StartsWith "With ?a .Total = Compute(.Lines, " && a.Pattern.Contains " : .Saved = ") a.Pattern
        }
        test "VB: a function's result is not assigned outside it" {
            let source =
                "Class A\n"
                + String.concat "" [ for i in 1 .. 3 -> $"    Function F(k As Integer) As Integer\n        F = Compute(Store.Lines(k), Ready.Now) + Format(\"system\", {i})\n        Log(k)\n    End Function\n" ]
                + "End Class\n"
            let found = patterns Map.empty [ "src/A.vb", source ]
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (p.Contains "F =" || p.StartsWith "?a =") p
        }
        test "F#: a run's statements are parted by ;" {
            let body (lead: string) (tail: string) =
                [ lead
                  "sb.AppendLine(\"name: \" + Names.First) |> ignore"
                  "sb.AppendLine(\"kind: \" + Kinds.Default) |> ignore"
                  "sb.AppendLine(\"size: \" + Sizes.Large) |> ignore"
                  tail ]
                |> List.map (fun l -> "    " + l + "\n")
                |> String.concat ""
            let files =
                inFs [ "let one (sb: System.Text.StringBuilder) (k: int) =\n" + body "openIt k" "done' k" + "\n"
                       "let two (sb: System.Text.StringBuilder) (b: bool) =\n" + body "if b then halt ()" "finish b 3" ]
            let a = one (sharedRuns files)
            Check.equal
                a.Pattern
                "?a.AppendLine(\"name: \" + Names.First) |> ignore; ?a.AppendLine(\"kind: \" + Kinds.Default) |> ignore; ?a.AppendLine(\"size: \" + Sizes.Large) |> ignore"
                ""
        }
        test "two copies of a long run of alike blocks pair in linear time" {
            let blocks = String.concat "" [ for i in 0 .. 999 -> $"        if (x == {i}) {{ Log.Write(x, {i}); Store.Save(x + {i}); }}\n" ]
            let methods = [ "One", "int x", blocks; "Two", "int x", blocks ]
            let clock = System.Diagnostics.Stopwatch.StartNew ()
            let r = Core.analyzeFiles (inCs methods) Core.defaultOptions
            Check.isLessThan clock.Elapsed.TotalSeconds 10.0 "every block against every other took 30 s"
            Check.equal (one r.SharedRuns.Value).Uses 2 "the whole run"
            Check.isTrue (r.Abstractions.Value |> List.exists (fun a -> a.Pattern = "if (?a == ?b) { Log.Write(?a, ?b); Store.Save(?a + ?b); }")) "the blocks generalized"
        }
        test "a long body of short runs between writes to a parameter is parted in linear time" {
            let body = copies "" "        Log.Write(k, Level.Info, Clock.Now);\n        Audit.Record(k, User.Current, Mode.Strict);\n        k = Reset(k);\n" 20000
            let runs, seconds = runsOfCopies body body
            Check.isLessThan seconds 10.0 "searching each run's sides again took 70 s"
            Check.equal (runs |> List.map _.Pattern) [ "Log.Write(?a, Level.Info, Clock.Now); Audit.Record(?a, User.Current, Mode.Strict);" ] ""
        }
        test "a run is found at the offset where its declarations are used only in it" {
            let pair = "var {0} = text.Split(',', Options.Trim, Culture.Invariant);\n        Log.Write(\"parts\", {0}.Length, Level.Info, Clock.Now, User.Current);\n        "
            let pairs = System.String.Format (pair, "first") + System.String.Format (pair, "second")
            let files =
                inCs [ "One", "string text, int k", "Open(k);\n        " + pairs + "Finish(first, k);"
                       "Two", "string text, bool b", "if (b) Stop();\n        " + pairs + "Close(second, b, 3);" ]
            Check.equal
                (runPatterns files)
                [ "var ?a = ?b.Split(',', Options.Trim, Culture.Invariant); Log.Write(\"parts\", ?a.Length, Level.Info, Clock.Now, User.Current);" ]
                "One's second pair with Two's first"
        }
        test "two long runs of alike statements, one with a statement more, pair in linear time" {
            let group = "        Store.Save(k, Level.Info, Clock.Now);\n"
            let runs, seconds = runsOfCopies (copies "        Open(k);\n" group 40000) (copies "" group 40000)
            Check.isLessThan seconds 15.0 "every statement against every other took 79 s"
            Check.isNonEmpty runs ""
        }
        testList "gapped runs" [
            let csRun = [ "var total = o.Lines.Sum(l => l.Price * l.Qty);"; "var tax = total * o.Rate;"; "var shipping = o.Weight > 10 ? 12m : 5m;"
                          "var grand = total + tax + shipping;"; "Printer.Print(\"Total\", grand);"; "Audit.Write(o.Id, grand);" ]
            let vbRun = [ "Dim total = o.Lines.Sum(Function(l) l.Price * l.Qty)"; "Dim tax = total * o.Rate"; "Dim shipping = If(o.Weight > 10, 12D, 5D)"
                          "Dim grand = total + tax + shipping"; "Printer.Print(\"Total\", grand)"; "Audit.Write(o.Id, grand)" ]
            let fsRun = [ "printer.Print (\"Total\", total * o.Rate)"; "audit.Write (o.Id, total + o.Weight)"; "store.Save (o.Id, total - o.Rate)"; "log.Info (o.Id, total * 2m)" ]
            let into (at: int) (extra: string list) (run: string list) = List.take at run @ extra @ List.skip at run
            let cs (two: string list) = inCs [ "One", "Order o", String.concat " " csRun; "Two", "Order o", String.concat " " two ]
            let vb (two: string list) = inVb [ "One", "o As Order", vbRun; "Two", "o As Order", two ]
            let fs (two: string list) =
                let body (lines: string list) = String.concat "" [ for l in lines -> $"    {l}\n" ]
                inFs [ "let one (o: Order) (total: decimal) =\n" + body fsRun; "\nlet two (o: Order) (total: decimal) =\n" + body two ]
            let fsAny files = (Core.analyzeFiles files { Core.defaultOptions with Thresholds = anyCopy }).SharedRuns |> Option.defaultValue []
            let full (runs: Abstraction list) = runs |> List.filter (fun a -> a.Uses = 2 && a.Gaps > 0)
            test "a run steps over a statement that touches none of its locals" {
                let run = one (full (sharedRuns (cs (into 1 [ "Clock.Tick();" ] csRun))))
                Check.isTrue (run.Pattern.StartsWith "var ?a = ?b.Lines.Sum(") "the first statement too"
                Check.equal run.Gaps 1 ""
                Check.isFalse (run.Pattern.Contains "Tick") "the pattern leaves the gap out"
                let vbRun' = one (full (sharedRuns (vb (into 1 [ "Clock.Tick()" ] vbRun))))
                Check.isTrue (vbRun'.Pattern.StartsWith "Dim ?a = ?b.Lines.Sum(") ""
                let fsRun' = fsAny (fs (into 1 [ "clock.Tick ()" ] fsRun)) |> List.filter (fun a -> a.Gaps > 0) |> List.maxBy _.Size
                Check.equal (fsRun'.Uses, fsRun'.Gaps) (2, 1) ""
                Check.stringContains fsRun'.Pattern "log.Info" "all four statements"
                Check.stringContains fsRun'.Pattern "printer.Print" ""
                use doc = json (Core.analyzeFiles (cs (into 1 [ "Clock.Tick();" ] csRun)) Core.defaultOptions)
                let runs = doc.RootElement.GetProperty "shared_runs"
                Check.isTrue (runs.EnumerateArray () |> Seq.exists (fun r -> r.GetProperty("gaps").GetInt32 () = 1)) "JSON"
                Check.stringContains (Report.render (Core.analyzeFiles (cs (into 1 [ "Clock.Tick();" ] csRun)) Core.defaultOptions) 25) "| Saves | Uses | Params | Gaps |" "Markdown"
            }
            test "a pattern shows none of the statements its copies step over" {
                let pattern files = (sharedRuns files |> List.filter (fun a -> a.Uses = 2 && a.Gaps > 0) |> List.maxBy _.Size).Pattern
                let apart (pattern: string) joined =
                    Check.isFalse (pattern.Contains "Tick" || pattern.Contains "Tock") pattern
                    Check.stringContains pattern joined "the statements around the gap follow each other"
                let csApart = inCs [ "One", "Order o", String.concat " " (into 1 [ "Clock.Tick();" ] csRun); "Two", "Order o", String.concat "\n" (into 1 [ "if (Clock.Tock) { }" ] csRun) ]
                apart (pattern csApart) "; var ?d = ?a * ?b.Rate"
                let vbApart = inVb [ "One", "o As Order", into 1 [ "Clock.Tick()" ] vbRun; "Two", "o As Order", into 1 [ "Clock.Tock = 1" ] vbRun ]
                apart (pattern vbApart) " : Dim ?d = ?a * ?b.Rate"
                let body (lines: string list) = String.concat "" [ for l in lines -> $"    {l}\n" ]
                let fsApart = inFs [ "let one (o: Order) (total: decimal) =\n" + body (into 1 [ "clock.Tick ()" ] fsRun); "\nlet two (o: Order) (total: decimal) =\n" + body (into 1 [ "clock.Tock <- 1" ] fsRun) ]
                let fsPattern = (fsAny fsApart |> List.filter (fun a -> a.Gaps > 0) |> List.maxBy _.Size).Pattern
                apart fsPattern "; audit.Write"
            }
            test "a statement that writes what the run uses parts it" {
                Check.isEmpty (full (sharedRuns (cs (into 1 [ "total = Math.Round(total, 2);" ] csRun)))) "C#"
                Check.isEmpty (full (sharedRuns (vb (into 1 [ "total = Math.Round(total, 2)" ] vbRun)))) "VB"
                Check.isEmpty (fsAny (fs (into 1 [ "total <- total + 1m" ] fsRun)) |> List.filter (fun a -> a.Gaps > 0)) "F#"
            }
            test "a statement that reads what the run declared parts it" {
                let runs = sharedRuns (cs (into 2 [ "Console.WriteLine(tax);" ] csRun))
                Check.isEmpty (full runs) ""
                Check.isTrue (runs |> List.exists (fun a -> a.Gaps = 0 && a.Pattern.StartsWith "var ?a = ?b.Weight")) "the part after it still pairs"
            }
            test "a run that steps over any matches enough of its span" {
                let calls = [ "Printer.Print(\"Total\", o.Total);"; "Audit.Write(o.Id, o.Rate);"; "Store.Save(o.Id, o.Weight);"; "Log.Info(o.Id, o.Total * 2);" ]
                let files = inCs [ "One", "Order o", String.concat " " calls
                                   "Two", "Order o", String.concat " Clock.Tick(); " calls ]
                let at density = (Core.analyzeFiles files { Core.defaultOptions with Thresholds = limit "shared-runs" "min-match-density" density }).SharedRuns.Value
                Check.isEmpty (full (at 0.7)) "3 of 5 at best"
                Check.equal (one (full (at 0.6))).Gaps 2 "3 of 5"
                Check.equal (one (full (at 0.5))).Gaps 3 "4 of 7"
                Check.isEmpty (full (Core.analyzeFiles files { Core.defaultOptions with Thresholds = Map [ "shared-runs", Map [ "min-match-density", 0.5; "min-matched", 5.0 ] ] }).SharedRuns.Value) "5 matched"
            }
            test "max-gap bounds the statements stepped over in a row" {
                let files = cs (into 1 [ "Clock.Tick();"; "Clock.Tock();" ] csRun)
                Check.equal (one (full (sharedRuns files))).Gaps 2 "two in a row by default"
                let one' = Core.analyzeFiles files { Core.defaultOptions with Thresholds = limit "shared-runs" "max-gap" 1.0 }
                Check.isEmpty (full one'.SharedRuns.Value) ""
                for key, bad in [ "max-gap", -1.0; "min-matched", 1.0; "min-match-density", 0.0; "min-match-density", 1.5 ] do
                    Check.isNonEmpty (Thresholds.problems (limit "shared-runs" key bad)) key
            }
            test "two copies of a long run of alike blocks, one with gaps, pair in linear time" {
                let block i = $"        if (x == {i}) {{ Log.Write(x, {i}); Store.Save(x + {i}); }}\n"
                let one' = String.concat "" [ for i in 0 .. 1999 -> block i ]
                let two = String.concat "" [ for i in 0 .. 1999 -> block i + (if i % 50 = 25 then "        Clock.Tick();\n" else "") ]
                let clock = System.Diagnostics.Stopwatch.StartNew ()
                let r = Core.analyzeFiles (inCs [ "One", "int x", one'; "Two", "int x", two ]) Core.defaultOptions
                Check.isLessThan clock.Elapsed.TotalSeconds 20.0 "every pair of alike statements, each matched apart, is quadratic"
                Check.equal (r.SharedRuns.Value |> List.map _.Gaps |> List.max) 40 "the whole run, past every gap"
            }
            test "two long bodies, each a shared statement then one of its own over and over, pair in linear time" {
                let alternating save own = copies "" $"        Store.Save({save}Level.Info, Clock.Now);\n        {own}\n" 2500
                for save, own, slow in [ "k, ", "Log.Note(k, 1);", "walking from every pair of saves took 19 s"
                                         "", "k = k + 1;", "reading every skipped write of k anew took 170 s" ] do
                    let runs, seconds = runsOfCopies (alternating save own) (alternating save "Clock.Tick();")
                    Check.isLessThan seconds 10.0 slow
                    Check.isEmpty runs "a save in every other statement is too sparse"
            }
        ]
        test "VB: a run takes the declarations only it uses" {
            let a = sharedRuns (sharedVbRun (fun x -> $"Done({x})")) |> List.find (fun a -> a.Pattern.StartsWith "Dim ")
            Check.equal
                a.Pattern
                "Dim ?a = ?b.Split(\",\"c, Options.Trim) : Dim ?c = Sum(?a, Culture.Invariant, Mode.Strict) : Log.Write(\"total\", ?c, ?a.Length, Level.Info) : Audit.Record(?c, Clock.Now, User.Current, Level.Info) : Done(?d)"
                ""
            Check.equal (a.Uses, a.Arity) (2, 2) "the declared locals are no parameters"
            let used = runPatterns (sharedVbRun (fun x -> if x = "k" then "Done(PARTS)" else "Finish(b, parts)"))
            Check.isEmpty (used |> List.filter (fun p -> p.Contains ".Split" && p.Contains "Log")) (String.concat "\n" used)
            hasPatternStarting "Dim ?a = Sum(?b, " used
        }
        test "VB: a run leaves out Const and Static locals, and stops at a jump" {
            let replaced (was: string) (now: string) = sharedVbRun (fun x -> $"Done({x})") |> List.map (fun (p, text: string) -> p, text.Replace (was, now))
            for keyword in [ "Const"; "Static" ] do
                let found = runPatterns (replaced "Dim total" (keyword + " total"))
                Check.isEmpty (found |> List.filter (fun p -> p.Contains " total" || p.StartsWith "Dim ")) (String.concat "\n" found)
            let found = runPatterns (replaced "Done(" "If Ready.Now Then Exit Sub\n        Done(")
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (p.Contains "Exit") p
        }
        test "VB and C# code make no pattern together" {
            let call = "Log.Write(Format(Kind.Info, Clock.Now), Level.High, Target.Console)"
            let found = patterns Map.empty (inVb [ "One", "", [ call ] ] @ inCs [ "Two", "", call + ";" ])
            Check.isEmpty found ""
        }
        test "runs have a list of their own, in every format" {
            let files = sharedRun (fun x -> $"Done({x});")
            let r = Core.analyzeFiles files Core.defaultOptions
            let run = one r.SharedRuns.Value
            Check.isFalse (r.Abstractions.Value |> List.exists (fun a -> a.Pattern = run.Pattern)) "not among the abstractions"
            use doc = json r
            Check.equal (doc.RootElement.GetProperty("shared_runs").[0].GetProperty("pattern").GetString ()) run.Pattern ""
            Check.equal (doc.RootElement.GetProperty("summary").GetProperty("shared_runs").GetInt32 ()) 1 ""
            Check.stringContains (Report.render r 25) "## Shared statement runs\n\n" "Markdown"
            Check.stringContains (Html.render r 25) "<section id=\"shared-runs\">" "HTML"
            let off = Core.analyzeFiles files { Core.defaultOptions with Abstractions = false }
            Check.isTrue off.SharedRuns.IsNone "skipped with the abstractions"
            Check.stringContains (Report.renderSharedRuns off 25) "Not looked for (`--no-abstractions`)." ""
        }
    ]

/// The one pattern methods make that say the same in different spellings,
/// the first spelling shown, and how many use it.
let private shared files =
    let a = one (search Map.empty files)
    a.Pattern, a.Uses

/// Each spelling as the body of a C# method of its own.
let private spellings parameters bodies = inCs (bodies |> List.mapi (fun i body -> $"M{i}", parameters, body))

/// A definition's term as its labels and child counts.
let private termOf path source =
    let term = (Core.analyzeSource path source).Functions.Head.Term.Value
    Array.zip (term.Labels |> Array.map Terms.labelText) term.Children

let private csTerm body = termOf "A.cs" $"class A {{ void M(Order o, int a, int b) {{ {body} }} }}"

/// The nodes of a C# method's body as written, as pattern sizes count them.
let private csSize body =
    let term = (Core.analyzeSource "A.cs" $"class A {{ void M(Order o, int a, int b) {{ {body} }} }}").Functions.Head.Term.Value
    Array.map2 (fun (f: TermFlags) folded -> (if f.HasFlag TermFlags.Wrapper then 0 else 1) + folded) term.Flags term.Folded |> Array.sum

/// The patterns found, with their uses and size.
let private foundIn files = search Map.empty files |> List.map (fun a -> a.Pattern, a.Uses, a.Size)

[<Tests>]
let canonical =
    testList "equivalent spellings" [
        test "C#: a flipped comparison is the one it flips" {
            for canonical, flipped, pattern in [ "o.Total < limit", "limit > o.Total", "?a.Total < ?b"; "o.Total <= limit", "limit >= o.Total", "?a.Total <= ?b" ] do
                let body condition = $"if ({condition}) Audit.Flag(o, Level.High, Clock.Now);"
                Check.equal (shared (spellings "Order o, int limit" [ body canonical; body flipped ])) ($"if ({pattern}) Audit.Flag(?a, Level.High, Clock.Now);", 2) canonical
        }
        test "C#: a negated == is a !=, and a negated != an ==" {
            let body condition = $"if ({condition}) Audit.Flag(o, Level.High, Clock.Now);"
            Check.equal (shared (spellings "Order o, int code" [ body "o.Code != code"; body "!(o.Code == code)" ])) ("if (?a.Code != ?b) Audit.Flag(?a, Level.High, Clock.Now);", 2) "!="
            Check.equal (shared (spellings "Order o, int code" [ body "o.Code == code"; body "!(o.Code != code)" ])) ("if (?a.Code == ?b) Audit.Flag(?a, Level.High, Clock.Now);", 2) "=="
        }
        test "C#: every null test is x == null, and every not-null test x != null" {
            let body condition = $"if ({condition}) Audit.Flag(o, Level.High, Clock.Now);"
            Check.equal (shared (spellings "Order o" [ for c in [ "o.Owner == null"; "o.Owner is null"; "null == o.Owner" ] -> body c ])) ("if (?a.Owner == null) Audit.Flag(?a, Level.High, Clock.Now);", 3) "null"
            let notNull = [ "o.Owner != null"; "o.Owner is not null"; "null != o.Owner"; "!(o.Owner is null)"; "!(o.Owner == null)" ]
            Check.equal (shared (spellings "Order o" [ for c in notNull -> body c ])) ("if (?a.Owner != null) Audit.Flag(?a, Level.High, Clock.Now);", 5) "not null"
        }
        test "C#: x = x op e is x op= e" {
            for op in [ "+"; "-"; "*"; "/"; "%"; "&"; "|"; "^"; "<<"; ">>"; ">>>"; "??" ] do
                let bodies = [ $"o.Total {op}= Fee(o.Lines, Region.Default, Clock.Now);"; $"o.Total = o.Total {op} Fee(o.Lines, Region.Default, Clock.Now);" ]
                Check.equal (shared (spellings "Order o" bodies)) ($"?a.Total {op}= Fee(?a.Lines, Region.Default, Clock.Now);", 2) op
            Check.isFalse (csTerm "a = b + a;" = csTerm "a += b;") "+ isn't taken to commute"
            Check.isFalse (csTerm "a = b - 1;" = csTerm "a -= 1;") "only the target itself"
        }
        test "C#: x = x op e stays apart from x op= e in an initializer, or where the target would run code twice" {
            let compound body = csTerm body |> Array.exists (fun (label, _) -> label.StartsWith "AddAssignmentExpression")
            for body in
                [ "var x = new Order { Total = Total + b };"
                  "var x = o with { Total = Total + b };"
                  "var x = new { Total = Total + b };"
                  "var x = new Order { Lines = { Total = Total + b } };" ] do
                Check.isFalse (compound body) body
            for target in [ "a[i++]"; "a[--i]"; "a[Next()]"; "Find(o).Total"; "a[i = b]"; "(await Load(o)).Total"; "a[i ?? b]" ] do
                Check.isFalse (compound $"{target} = {target} + 1;") target
            for target in [ "a"; "o.Total"; "this.Total"; "base.Total"; "o.Lines[0].Total"; "a[i, \"x\"]"; "a[b].Total" ] do
                Check.equal (csTerm $"{target} = {target} + 1;") (csTerm $"{target} += 1;") target
        }
        test "VB: x = x op e stays apart from x op= e in a With initializer, or where the target may run code twice" {
            let vbTerm line = termOf "A.vb" $"Class A\n    Sub M(o As Order, a As Integer())\n        {line}\n    End Sub\nEnd Class\n"
            let compound line = vbTerm line |> Array.exists (fun (label, _) -> label.StartsWith "vb:AddAssignmentStatement")
            Check.isFalse (compound "Dim x = New Order With {.Total = .Total + 1}") "With initializer"
            Check.isFalse (compound "a(Next()) = a(Next()) + 1") "a call in the target"
            Check.isFalse (compound "Find(o).Total = Find(o).Total + 1") "a call"
            for target in [ "o.Total"; "Me.Total"; "Total" ] do
                Check.equal (vbTerm $"{target} = {target} + 1") (vbTerm $"{target} += 1") target
        }
        test "C#: if (!c) A else B is if (c) B else A" {
            let bodies = [ "if (o.Paid) Ship(o, Carrier.Default); else Hold(o, Reason.Unpaid);"; "if (!o.Paid) Hold(o, Reason.Unpaid); else Ship(o, Carrier.Default);" ]
            Check.equal (shared (spellings "Order o" bodies)) ("if (?a.Paid) Ship(?a, Carrier.Default); else Hold(?a, Reason.Unpaid);", 2) ""
            Check.isFalse (csTerm "if (!o.Paid) Hold(o);" = csTerm "if (o.Paid) Hold(o);") "not without an else"
        }
        test "An if with an else reads != as == with its branches swapped, as the language allows" {
            Check.equal (csTerm "if (a != b) Hold(o); else Ship(o);") (csTerm "if (a == b) Ship(o); else Hold(o);") "C# !="
            Check.equal (csTerm "if (!(a == b)) Hold(o); else Ship(o);") (csTerm "if (a == b) Ship(o); else Hold(o);") "C# !(==)"
            Check.equal (csTerm "if (o.Owner is not null) Hold(o); else Ship(o);") (csTerm "if (o.Owner is null) Ship(o); else Hold(o);") "C# is not null"
            Check.isFalse (csTerm "if (a != b) Hold(o);" = csTerm "if (a == b) Hold(o);") "not without an else"
            let fs text = termOf "A.fs" $"module A\nlet f (o: Order) a b =\n    {text}\n"
            Check.equal (fs "if a <> b then o.Hold () else o.Ship ()") (fs "if a = b then o.Ship () else o.Hold ()") "F# <>"
            let vbTerm body = termOf "A.vb" $"Class A\n    Sub M(o As Order, x)\n        {body}\n    End Sub\nEnd Class\n"
            Check.equal (vbTerm "If x IsNot Nothing Then Hold(o) Else Ship(o)") (vbTerm "If x Is Nothing Then Ship(o) Else Hold(o)") "VB IsNot"
            Check.isFalse (vbTerm "If x <> 1 Then Hold(o) Else Ship(o)" = vbTerm "If x = 1 Then Ship(o) Else Hold(o)") "VB <> may be Nothing"
            let body = "if (o.Total != b) Hold(o, Reason.Unpaid); else Ship(o, Carrier.Default);"
            let found, uses = shared (inCs [ "M0", "Order o, int b", body; "M1", "Order o, int b", "if (o.Total == b) Ship(o, Carrier.Default); else Hold(o, Reason.Unpaid);" ])
            Check.equal uses 2 found
            Check.isFalse (found.StartsWith "if (?a) Hold") "a variable can't stand for a != b read as =="
        }
        test "VB: Not reads through every layer of parentheses" {
            let vbTerm body = termOf "A.vb" $"Class A\n    Sub M(o As Order, x)\n        {body}\n    End Sub\nEnd Class\n"
            Check.equal (vbTerm "Log(Not ((x = 1)))") (vbTerm "Log(x <> 1)") "Not ((x = 1))"
            Check.equal (vbTerm "If Not ((TypeOf o Is Refund)) Then Hold(o) Else Ship(o)") (vbTerm "If TypeOf o Is Refund Then Ship(o) Else Hold(o)") "If Not (())"
        }
        test "A pattern inside a rewritten assignment's target shows none of its value" {
            let chain x = $"{x}.Customer.Account.Ledger.Entries.Last.Balance"
            let o, p, q = chain "o", chain "p", chain "q"
            let found = foundIn (inCs [ "M0", "Order o, int b", $"{o} = {o} + b;"; "M1", "Order p", $"Log({p});"; "M2", "Order q", $"Audit({q});" ])
            Check.equal found [ "?a.Customer.Account.Ledger.Entries.Last", 3, 10 ] ""
        }
        test "C#: && and || keep their operands' order, so copies whose operands differ match" {
            let captcha = [ for page in [ "Blog"; "Vendor"; "Contact"; "Newsletter"; "Wishlist" ] -> $"if (_captcha.Enabled && _captcha.ShowOn{page} && !valid) Fail(Messages.Captcha, Level.High);" ]
            Check.contains (foundIn (spellings "bool valid" captcha)) ("if (_captcha.Enabled && ?a && !?b) Fail(Messages.Captcha, Level.High);", 5, 15) "captcha"
            let cancel first = $"if ({first} && !source.IsCancellationRequested && source.Token.CanBeCanceled) {{ source.Cancel(); source.Dispose(); }}"
            let found, uses = shared (spellings "CancellationTokenSource source, bool result" [ cancel "source != null"; cancel "result" ])
            Check.equal uses 2 found
        }
        test "C#: +, * and && keep their operands' order, and < is not <=" {
            Check.isFalse (csTerm "Log(a + b);" = csTerm "Log(b + a);") "+"
            Check.isFalse (csTerm "Log(a * b);" = csTerm "Log(b * a);") "*"
            Check.isFalse (csTerm "Log(o.Paid && o.Lines.Any());" = csTerm "Log(o.Lines.Any() && o.Paid);") "&&"
            Check.isFalse (csTerm "Log(a < b);" = csTerm "Log(a <= b);") "< and <="
            Check.isFalse (csTerm "Log(a < b);" = csTerm "Log(a > b);") "< and >"
            Check.equal (csTerm "Log(a < b);") (csTerm "Log(b > a);") "a flip"
        }
        test "VB: flipped comparisons, Not, Nothing tests, compound assignment and If Not are spelled one way" {
            let vb condition = [ $"If {condition} Then Audit.Flag(o, Level.High, Clock.Now)" ]
            let sharedVb parameters bodies = shared (inVb (bodies |> List.mapi (fun i body -> $"M{i}", parameters, body)))
            Check.equal (sharedVb "o As Order, limit As Integer" [ vb "o.Total < limit"; vb "limit > o.Total" ]) ("If ?a.Total < ?b Then Audit.Flag(?a, Level.High, Clock.Now)", 2) "flip"
            Check.equal (sharedVb "o As Order, code As Integer" [ vb "o.Code <> code"; vb "Not (o.Code = code)" ]) ("If ?a.Code <> ?b Then Audit.Flag(?a, Level.High, Clock.Now)", 2) "Not ="
            Check.equal (sharedVb "o As Order" [ vb "o.Owner Is Nothing"; vb "Nothing Is o.Owner" ]) ("If ?a.Owner Is Nothing Then Audit.Flag(?a, Level.High, Clock.Now)", 2) "Is Nothing"
            Check.equal (sharedVb "o As Order" [ vb "o.Owner IsNot Nothing"; vb "Not o.Owner Is Nothing"; vb "Nothing IsNot o.Owner" ]) ("If ?a.Owner IsNot Nothing Then Audit.Flag(?a, Level.High, Clock.Now)", 3) "IsNot Nothing"
            Check.equal (sharedVb "o As Order" [ [ "o.Total += Fee(o.Lines, Region.Default, Clock.Now)" ]; [ "o.Total = o.Total + Fee(o.Lines, Region.Default, Clock.Now)" ] ]) ("?a.Total += Fee(?a.Lines, Region.Default, Clock.Now)", 2) "+="
            let ifElse condition a b = [ $"If {condition} Then"; $"    {a}"; "Else"; $"    {b}"; "End If" ]
            let ship, hold = "Ship(o, Carrier.Default, Clock.Now)", "Hold(o, Reason.Unpaid, Clock.Now)"
            let found, uses = sharedVb "o As Order" [ ifElse "TypeOf o Is Refund" ship hold; ifElse "Not TypeOf o Is Refund" hold ship ]
            Check.equal uses 2 found
            Check.stringStarts found "If TypeOf ?a Is Refund Then" "If Not"
        }
        test "VB: If Not c swaps its branches only where c is a Boolean by its syntax" {
            let vbTerm body = termOf "A.vb" $"Class A\n    Sub M(o As Order, flag, x)\n        {body}\n    End Sub\nEnd Class\n"
            let swaps c = vbTerm $"If Not {c} Then Hold(o) Else Ship(o)" = vbTerm $"If {c} Then Ship(o) Else Hold(o)"
            Check.isFalse (swaps "flag") "Not of a Boolean? or an Integer"
            Check.isFalse (swaps "(x = 1)") "a comparison may be Nothing"
            Check.isFalse (swaps "(x < 1 AndAlso o.Owner Is Nothing)") "AndAlso of a comparison"
            Check.isTrue (swaps "TypeOf o Is Refund") "TypeOf"
            Check.isTrue (swaps "(o.Owner Is Nothing OrElse TypeOf o Is Refund)") "OrElse of Booleans"
            Check.isTrue (swaps "(Not o.Owner Is Nothing AndAlso True)") "Not and a literal"
            Check.equal (vbTerm "If Not (x Is Nothing) Then Hold(o) Else Ship(o)") (vbTerm "If x IsNot Nothing Then Hold(o) Else Ship(o)") "Not Is as IsNot"
            Check.equal (vbTerm "Log(Not (x = 1))") (vbTerm "Log(x <> 1)") "Not = as <>"
        }
        test "F#: flipped comparisons, not, null tests and if not are spelled one way" {
            let fs = termOf "A.fs"
            let body text = $"module A\nlet f (o: Order) a b =\n    {text}\n"
            Check.equal (fs (body "if a < b then 1 else 2")) (fs (body "if b > a then 1 else 2")) ">"
            Check.equal (fs (body "if a <= b then 1 else 2")) (fs (body "if b >= a then 1 else 2")) ">="
            Check.equal (fs (body "a <> b")) (fs (body "not (a = b)")) "not ="
            Check.equal (fs (body "a = b")) (fs (body "a <> b |> not")) "not <>"
            Check.equal (fs (body "o.Owner = null")) (fs (body "isNull o.Owner")) "isNull"
            Check.equal (fs (body "o.Owner = null")) (fs (body "null = o.Owner")) "null first"
            Check.equal (fs (body "o.Owner <> null")) (fs (body "not (isNull o.Owner)")) "not isNull"
            Check.equal (fs (body "if a then o.Ship () else o.Hold ()")) (fs (body "if not a then o.Hold () else o.Ship ()")) "if not"
            Check.isFalse (fs (body "o.Paid && a < b") = fs (body "a < b && o.Paid")) "&&"
            Check.isFalse (fs (body "a + b") = fs (body "b + a")) "+"
            Check.isFalse (fs (body "a < b") = fs (body "a <= b")) "<="
        }
        test "F#: && and || keep their operands' order, so copies whose operands differ match" {
            let nots = inFs [ for i, (a, b, c) in List.indexed [ "Paid", "Shipped", "Held"; "Open", "Closed", "Lost"; "Read", "Sent", "Kept" ] -> $"let f{i} (o: Order) = if not o.{a} && not o.{b} && not o.{c} then invalidOp \"closed\"\n" ]
            Check.contains (foundIn nots |> List.map (fun (p, uses, _) -> p, uses)) ("if not ?a && not ?b && not ?c then invalidOp \"closed\"", 3) "not"
            let bigness = inFs [ for i, (a, b, c) in List.indexed [ "TypeDef", "TypeRef", "TypeSpec"; "Field", "Param", "Property"; "Method", "Event", "Module" ] -> $"let g{i} () = bigness 2 Tables.{a} || bigness 2 Tables.{b} || bigness 2 Tables.{c}\n" ]
            Check.contains (foundIn bigness |> List.map (fun (p, uses, _) -> p, uses)) ("bigness 2 ?a || bigness 2 ?b || bigness 2 ?c", 3) "bigness"
        }
        test "A pattern first used in a rewritten spelling shows that use's code, each variable in place" {
            let assigned (x: string) (op: string) = $"{x}.Total {op} Fee({x}.Lines, Region.Default, Clock.Now);"
            let written, compound = ("M0", "Order o", assigned "o" "= o.Total +"), ("M1", "Order p", assigned "p" "+=")
            for files in [ inCs [ written; compound ]; inCs [ compound; written ] ] do
                Check.equal (shared files) (assigned "?a" "= ?a.Total +", 2) "x = x + e"
            let vb (m, ps, line) = m, ps, [ line ]
            let sharedVb methods = shared (inVb (List.map vb methods))
            Check.equal (sharedVb [ "M0", "o As Order", "o.Total = o.Total + Fee(o.Lines, Region.Default, Clock.Now)"; "M1", "p As Order", "p.Total += Fee(p.Lines, Region.Default, Clock.Now)" ]) ("?a.Total = ?a.Total + Fee(?a.Lines, Region.Default, Clock.Now)", 2) "VB"
            let body (condition: string) (order: string) = $"if ({condition}) Audit.Flag({order}, Level.High, Clock.Now);"
            for first, other, condition, order in
                [ "limit > o.Total", "o.Total < limit", "?a > ?b.Total", "?b"
                  "!(o.Total == limit)", "o.Total != limit", "!(?a.Total == ?b)", "?a"
                  "null == o.Owner", "o.Owner == null", "null == ?a.Owner", "?a"
                  "null == o.Owner", "o.Owner == limit", "?a == ?b.Owner", "?b"
                  "o.Owner is null", "o.Owner == null", "?a.Owner is null", "?a"
                  "o.Owner is null", "o.Owner == limit", "?a.Owner == ?b", "?a"
                  "o.Owner is not null", "o.Owner != limit", "?a.Owner != ?b", "?a" ] do
                Check.equal (shared (spellings "Order o, Owner limit" [ body first "o"; body other "o" ])) (body condition order, 2) first
            let swapped = [ "if (!o.Paid) Hold(o, Reason.Unpaid); else Ship(o, Carrier.Default);"; "if (o.Paid) Ship(o, Carrier.Default); else Hold(o, Reason.Unpaid);" ]
            Check.equal (shared (spellings "Order o" swapped)) ("if (!?a.Paid) Hold(?a, Reason.Unpaid); else Ship(?a, Carrier.Default);", 2) "if (!c)"
            let fs = inFs [ "let f0 (o: Order) y = if isNull o.Owner then Audit.flag o Level.High Clock.Now\n"; "let f1 (o: Order) y = if o.Owner = y then Audit.flag o Level.High Clock.Now\n" ]
            Check.equal (shared fs) ("if ?a.Owner = ?b then Audit.flag ?a Level.High Clock.Now", 2) "F#: isNull"
        }
        test "C#: a pattern's size and the min-size gate count the code as written, not its rewritten term" {
            let asserts test = spellings "Order o" [ for p in [ "Owner"; "Payer"; "Carrier" ] -> $"Debug.Assert(o.{p} {test});" ]
            Check.contains (foundIn (asserts "is not null")) ("Debug.Assert(?a is not null);", 3, 8) "is not null"
            Check.equal (foundIn (asserts "!= null")) [] "!= null is smaller"
            for written, rewritten, folded in
                [ "Log(a > b);", "Log(b < a);", 0
                  "Log(!(a == b));", "Log(a != b);", 1
                  "Log(o.Owner is not null);", "Log(o.Owner != null);", 2
                  "Log(o.Owner is null);", "Log(o.Owner == null);", 1
                  "Log(null == o.Owner);", "Log(o.Owner == null);", 0
                  "a = a + b;", "a += b;", 2
                  "o.Total = o.Total + b;", "o.Total += b;", 4
                  "if (!o.Paid) Hold(o); else Ship(o);", "if (o.Paid) Ship(o); else Hold(o);", 1 ] do
                Check.equal (csSize written) (csSize rewritten + folded) written
        }
    ]

module DotnetMetrics.Tests.AbstractionTests

open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private files = [ "src/A.cs", "class A { int M(int x) { return x + 1; } }\n" ]

let private analyzed abstractions = Core.analyzeFiles files { Core.defaultOptions with Abstractions = abstractions }

let private site name line = { Path = "src/A.cs"; Name = name; Line = line; EndLine = line + 2 }

let private found =
    { Pattern = "Guard(?a, nameof(?a))"
      Size = 9
      Arity = 1
      Uses = 3
      Saving = 8
      Sites = [ site "A.M" 1; site "A.N" 5; site "A.O" 9; site "A.P" 13 ] }

let private withFound list = { analyzed true with Abstractions = Some list }

let private json (r: AnalysisResult) = JsonDocument.Parse (Json.render r)

/// A class of methods, each with the given parameters and body.
let private cs name (methods: (string * string * string) list) =
    let ms = methods |> List.map (fun (m, ps, body) -> $"    void {m}({ps})\n    {{\n        {body}\n    }}\n") |> String.concat ""
    $"class {name}\n{{\n{ms}}}\n"

let private search (limits: Limits) files =
    (Core.analyzeFiles files { Core.defaultOptions with Thresholds = limits }).Abstractions |> Option.defaultValue []

let private patterns limits files = search limits files |> List.map _.Pattern

[<Tests>]
let tests =
    testList "abstractions" [
        test "saving is what the uses save, less choosing the new method and its definition" {
            Check.equal (Abstractions.saving 40.0 1024L 2.0 1 4) 80.0 "4 × (40 − log2 (1024 / 4)) − (40 + 4 × 2)"
            Check.isLessThan (Abstractions.saving 10.0 1024L 2.0 4 2) 0.0 "two small uses don't pay"
        }
        test "the thresholds default and check their values" {
            Check.equal (Map.find "abstractions" Thresholds.defaults) (Map [ "max-arity", 4.0; "min-size", 8.0 ]) ""
            Check.isEmpty (Thresholds.problems (Map [ "abstractions", Map [ "min-size", 12.0; "max-arity", 3.0 ] ])) ""
            Check.equal (Thresholds.problems (Map [ "abstractions", Map [ "min-size", 2.5 ] ])) [ "abstractions.min-size should be a whole number" ] ""
        }
        test "a shape shared across files is found, tests aside" {
            let files =
                [ "src/A.cs", cs "A" [ "One", "Order m, int k", "m.Status = Compute(m.Lines[k], Ready.Now) + Format(\"system\", k);"
                                       "Two", "Customer c, int j", "c.Status = Compute(c.Lines[j], Ready.Now) + Format(\"system\", j);" ]
                  "src/B.cs", cs "B" [ "Three", "Invoice inv, int q", "inv.Status = Compute(inv.Lines[q], Ready.Now) + Format(\"system\", q);" ]
                  "tests/C.cs", cs "C" [ "Four", "Invoice inv, int q", "inv.Status = Compute(inv.Lines[q], Ready.Now) + Format(\"system\", q);" ] ]
            match search Map.empty files with
            | [ a ] ->
                Check.equal a.Pattern "?a.Status = Compute(?a.Lines[?b], Ready.Now) + Format(\"system\", ?b);" "the same pair of locals is one variable"
                Check.equal (a.Uses, a.Arity) (3, 2) "the copy in tests is left out"
                Check.equal (a.Sites |> List.map (fun p -> p.Path, p.Name)) [ "src/A.cs", "A.One"; "src/A.cs", "A.Two"; "src/B.cs", "B.Three" ] ""
                Check.isGreaterThan a.Saving 0 ""
            | found -> failtestf "expected one, found %A" found
        }
        test "they go by the project's limits" {
            let files =
                [ "src/A.cs", cs "A" [ for i in 1 .. 3 -> $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});" ] ]
            Check.isNonEmpty (search Map.empty files) "by default"
            Check.isEmpty (search (Map [ "abstractions", Map [ "min-size", 40.0 ] ]) files) "too small"
            Check.isEmpty (search (Map [ "abstractions", Map [ "max-arity", 1.0 ] ]) files) "too many parameters"
        }
        test "a local the pattern declares is not a parameter" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for v, n in [ "x", 1; "y", 2; "z", 3 ] -> $"M{n}", "", $"foreach (var {v} in Store.Default.Orders) {{ {v}.Save(Store.Default, {v}.Id + {n}); }}" ] ]
            match search Map.empty files with
            | top :: _ ->
                Check.equal top.Pattern "foreach (var ?a in Store.Default.Orders) { ?a.Save(Store.Default, ?a.Id + ?b); }" ""
                Check.equal top.Arity 1 "only the number is a parameter"
            | [] -> failtest "expected one"
        }
        test "a parameter never stands for a name, a type or something written to" {
            let files =
                [ "src/A.cs",
                  cs "A" [ "M1", "Order o", "o.Total = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                           "M2", "Order o", "o.Count = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                           "M3", "Order o", "o.Weight = Compute(o.Lines, Rates.Current, Rounding.Bankers).Apply(o);"
                           "M4", "Order o", "Total(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));"
                           "M5", "Order o", "Count(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));"
                           "M6", "Order o", "Weight(o).Change(Compute(o.Lines, Rates.Current, Rounding.Bankers));" ] ]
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
                [ "src/A.cs",
                  cs "A" [ "M1", "Order o", "Save(o.Lines.Where(x => x.Total > Limits.Default).Select(x => x.Price).ToList());"
                           "M2", "Order o", "Save(o.Lines.Where(y => y.Total > Limits.Default).Select(y => y.Weight * 2).ToList());"
                           "M3", "Order o", "Save(o.Lines.Where(z => z.Total > Limits.Default).Select(z => Tax(z)).ToList());" ] ]
            let found = patterns Map.empty files
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (System.Text.RegularExpressions.Regex.IsMatch (p, @"=> \?[a-z]\)")) p
        }
        test "a pattern holding a chosen one, or inside it, drops out" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Format(Kind.Info, Clock.Now, {i}), Level.High, Target.Console);" ] ]
            match search Map.empty files with
            | [ a ] -> Check.equal a.Uses 3 a.Pattern
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "a pattern reads on one line, as continued code does" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "Builder b", $"b\n            .Append(Header.Text) // the \"title\"\n            .Append(\n                Footer.Text /* end */)\n            .Append(\n                {i});" ] ]
            Check.contains (patterns Map.empty files) "?a.Append(Header.Text).Append(Footer.Text).Append(?b);" ""
        }
        test "F#: a shape shared across functions is found, its locals as parameters" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + "let one (m: Order) k =\n    m.Status <- compute (m.Lines.[k]) Ready.Now + format \"system\" k\n\n"
                  + "let two (c: Customer) j =\n    c.Status <- compute (c.Lines.[j]) Ready.Now + format \"system\" j\n\n"
                  + "let three (inv: Invoice) q =\n    inv.Status <- compute (inv.Lines.[q]) Ready.Now + format \"system\" q\n" ]
            match search Map.empty files with
            | [ a ] ->
                Check.isTrue (a.Pattern.EndsWith "compute (?a.Lines.[?b]) Ready.Now + format \"system\" ?b") a.Pattern
                Check.equal (a.Uses, a.Arity) (3, 2) ""
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "F#: a pipe reads as the call it makes, and a lambda's parameter is declared" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + "let a1 xs = xs |> List.map (fun x -> x.Name.Trim ()) |> String.concat \", \" |> printfn \"%s\"\n"
                  + "let a2 ys = ys |> List.map (fun y -> y.Name.Trim ()) |> String.concat \", \" |> printfn \"%s\"\n"
                  + "let a3 zs = printfn \"%s\" (String.concat \", \" (List.map (fun z -> z.Name.Trim ()) zs))\n" ]
            match search Map.empty files with
            | [ a ] ->
                Check.equal (a.Uses, a.Arity) (3, 1) a.Pattern
                Check.stringContains a.Pattern "(fun ?b -> ?b.Name.Trim ())" ""
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "F#: an operator and its operands are one node, so a chain of them is no pattern" {
            let files =
                [ "src/A.fs",
                  "module A\n\n" + String.concat "" [ for i in 1 .. 6 -> $"let f{i} a b c d = a + b + c + d + {i}\n" ] ]
            Check.isEmpty (search Map.empty files) ""
        }
        test "a parameter as deep as a generated chain is checked without running out of stack" {
            let chain = String.concat " + " (List.replicate 30000 "k")
            let files =
                [ "src/A.cs",
                  cs "A" [ for n in 1 .. 3 -> $"M{n}", "int k", $"foreach (var x in Store.Default.Orders) {{ x.Save(Store.Default, ({chain}) * {n}); }}" ] ]
            Check.isNonEmpty (search Map.empty files) ""
        }
        test "code declaring a local the rest of the method uses is not pulled out" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for n in 1 .. 3 -> $"M{n}", "", $"if (!int.TryParse(Settings.Default.Read(Section.Main, Kind.Port, {n}), out var value)) {{ Fail(); }} Use(value);" ] ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "out var") p
        }
        test "only the uses that can be pulled out are counted" {
            let target = "Store.Default.Orders[Index.First].Lines[Index.Last]"
            let files =
                [ "src/A.cs", cs "A" [ "M1", "", $"Use({target});"; "M2", "", $"{target} = Make();"; "M3", "", $"Bump(ref {target});" ] ]
            for a in search Map.empty files do
                Check.isFalse (a.Pattern = target) "one read, two writes"
        }
        test "a pattern of locals and operators alone is found" {
            let formula = "(a * b + c * d) * (a - b) / (c + d) - a * c"
            let files =
                [ "src/A.cs", cs "A" [ for m in [ "Use"; "Save"; "Print"; "Show" ] -> m + "It", "int a, int b, int c, int d", $"{m}({formula});" ] ]
            match search Map.empty files with
            | [ a ] -> Check.equal (a.Pattern, a.Uses) ("(?a * ?b + ?c * ?d) * (?a - ?b) / (?c + ?d) - ?a * ?c", 4) ""
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "code a chosen pattern holds whole is taken up with it" {
            let inner n = $"Format(Kind.Info, Clock.Now, Level.{n}, Target.Console, Mode.Plain)"
            let high = inner "High"
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Wrap(Header.Default, {high}), Channel.Main, Retry.Never, {i});"
                           for i, l in [ 4, "Low"; 5, "Mid" ] -> $"M{i}", "", $"Show({inner l}, Clock.Now);" ] ]
            for a in search Map.empty files do
                Check.isLessThan a.Uses 4 a.Pattern
        }
        test "a pattern reads its literals as written" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "", $"Emit(Format('\"', \"http://host\", Kind.Info, {i}), Level.High, Target.Console);" ] ]
            Check.contains (patterns Map.empty files) "Emit(Format('\"', \"http://host\", Kind.Info, ?a), Level.High, Target.Console);" ""
        }
        test "F#: decimal literals differ by their value" {
            let files =
                [ "src/A.fs",
                  "module A\n\n" + String.concat "" [ for i in 1 .. 3 -> $"let f{i} (m: Order) = m.Status <- compute (m.Lines.[0]) Ready.Now + charge \"system\" {i}.5m\n" ] ]
            match search Map.empty files with
            | [ a ] -> Check.equal a.Arity 2 a.Pattern
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "F#: a property's setter is searched as well as its getter" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + String.concat "" [ for t in [ "A"; "B"; "C" ] ->
                                           $"type {t} () =\n    member this.Status\n        with get () = 0\n        and set (v: int) = Store.Default.Write (Kind.Info, Clock.Now, compute (v + 1) Ready.Now, Target.Console, format \"system\" v)\n\n" ] ]
            match search Map.empty files with
            | [ a ] -> Check.equal a.Uses 3 a.Pattern
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "F#: an assignment to a local is not pulled out" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + String.concat "" [ for f, rest in [ "one", "total"; "two", "total + 1"; "three", "string total" ] ->
                                           $"let {f} (m: Order) k =\n    let mutable total = 0\n    total <- total + compute (m.Lines.[k]) Ready.Now + format \"system\" k\n    {rest}\n\n" ] ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "total <-" && not (p.Contains "let mutable")) p
        }
        test "C#: the targets of a deconstruction are not parameters" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for n in 1 .. 3 -> $"M{n}", "int k", "int lo = 0, hi = 0; (lo, hi) = Split(Store.Default.Range(Section.Main, k), Mode.Plain, Kind.Info); Use(lo, hi);" ] ]
            for p in patterns Map.empty files do
                Check.isFalse (p.Contains "(?a, ?b) =" || p.Contains "(?b, ?c) =") p
        }
        test "a use whose parameter needs a local the pattern declares is not counted" {
            let body arg = $"foreach (var x in Store.Default.Orders.Open.Today) {{ x.Save({arg}); }}"
            let files =
                [ "src/A.cs", cs "A" [ for i, arg in [ 1, "Level.High"; 2, "Level.Low"; 3, "Level.Mid"; 4, "x.Id"; 5, "Level.Top" ] -> $"M{i}", "", body arg ] ]
            match search Map.empty files |> List.filter (fun a -> a.Pattern.StartsWith "foreach") with
            | [ a ] ->
                Check.equal a.Uses 4 a.Pattern
                Check.isFalse (a.Sites |> List.exists (fun s -> s.Name = "A.M4")) "M4 passes x.Id"
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "matches of one pattern that overlap are counted once" {
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "Builder b", $"Emit(b.Append(Header{i}.Text, Kind.Info).Append(Body{i}.Text, Kind.Info).Append(Footer{i}.Text, Kind.Info).Append(Line{i}.End, Kind.Info));" ] ]
            for a in search Map.empty files do
                let appends = System.Text.RegularExpressions.Regex.Matches(a.Pattern, @"\.Append\(").Count
                Check.isTrue (a.Uses <= 3 * (4 / appends)) $"{a.Pattern}: {a.Uses} uses"
        }
        test "a pattern is listed only where its uses are" {
            let inner n = $"Format(Kind.Info, Clock.Now, Level.{n}, Target.Console, Mode.Plain)"
            let high = inner "High"
            let files =
                [ "src/A.cs",
                  cs "A" [ for i in 1 .. 3 -> $"M{i}", "", $"Log.Write(Wrap(Header.Default, {high}), Channel.Main, Retry.Never, {i});"
                           for i, l in [ 4, "High"; 5, "Low" ] -> $"M{i}", "", $"string s = {inner l}; Use(s);" ] ]
            match search Map.empty files |> List.filter (fun a -> a.Pattern.StartsWith "Format") with
            | [ a ] -> Check.equal (a.Uses, a.Sites |> List.map _.Name) (2, [ "A.M4"; "A.M5" ]) a.Pattern
            | found -> failtestf "expected one, found %A" (found |> List.map _.Pattern)
        }
        test "F#: a list comprehension doesn't hide the code around it" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + String.concat "" [ for f in [ "one"; "two"; "three" ] ->
                                           $"let {f} (xs: Order list) =\n    [ for x in xs -> x.Name.Trim () ] |> List.filter (fun n -> n.Length > 0) |> String.concat \", \" |> printfn \"%%s\"\n\n" ] ]
            Check.isNonEmpty (search Map.empty files) ""
        }
        test "copies are paired however many unlike ones sort between them" {
            // each copy's condition is shared by ten that call something else,
            // which no pattern can span with it, and which sort right after it
            let body condition call = $"if (Level == {condition}) {{ {call}(Store.Default.Orders, Format(\"system\", Ready.Now), Kind.Info); }}"
            let methods =
                [ for c in 1 .. 3 -> $"M{c}", "", body c "Log.Write"
                  for i in 0 .. 29 -> $"N{i}", "", body (i % 3 + 1) $"Other{i}" ]
            let found = patterns Map.empty [ "src/A.cs", cs "A" methods ]
            Check.isTrue (found |> List.exists (fun p -> p.StartsWith "if (Level == ?a) { Log.Write(")) (String.concat "\n" found)
        }
        test "locals are alike wherever no variable may stand" {
            // each loop names its variable differently, and loops over other calls sort among them
            let loop i name call = $"foreach (var {name} in Store.Default.Orders{i}) {{ {call}({name}.Id, Format(\"system\", Ready.Now), Kind.Info); }}"
            let methods =
                [ for i, name in List.indexed [ "first"; "second"; "third" ] -> $"M{i}", "", loop i name "Log.Write"
                  for i in 0 .. 29 -> $"N{i}", "", loop (i % 3) "x" $"Other{i}" ]
            let found = patterns Map.empty [ "src/A.cs", cs "A" methods ]
            Check.isTrue (found |> List.exists (fun p -> p.StartsWith "foreach (var ?a in ?b) { Log.Write(")) (String.concat "\n" found)
        }
        test "a use whose code can't stand where a variable does is no use" {
            // a block body is no value: a pattern whose lambda body is a variable can't take one
            let call i body = $"E{i}", "", $"Run(Store.Default.Orders.Where(x => {body}), Format(\"system\", Ready.Now), Kind.Info);"
            let methods =
                [ call 0 "Ready.Now"; call 1 "Ready.Later"; call 2 "Ready.Never"
                  call 3 "{ return Ready.Soon; }"; call 4 "{ return Ready.Late; }" ]
            let found = search Map.empty [ "src/A.cs", cs "A" methods ] |> List.filter (fun a -> a.Pattern.StartsWith "Run(")
            let expressions, blocks = [ "A.E0"; "A.E1"; "A.E2" ], [ "A.E3"; "A.E4" ]
            Check.isTrue (found |> List.exists (fun a -> a.Sites |> List.map _.Name = expressions)) $"%A{found}"
            for a in found do
                let sites = a.Sites |> List.map _.Name
                Check.isTrue (sites |> List.forall (fun s -> List.contains s expressions) || sites |> List.forall (fun s -> List.contains s blocks)) a.Pattern
        }
        test "test code is searched only when copies in it are looked for" {
            let methods = [ for i in 1 .. 3 -> $"M{i}", "Order m", $"m.Status = Compute(m.Lines[{i}], Ready.Now) + Format(\"system\", {i});" ]
            let files = [ "tests/A.cs", cs "A" methods ]
            let run inTests = Core.analyzeFiles files { Core.defaultOptions with DuplicatesInTests = inTests }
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
            let r = Core.analyzeFiles [ "tests/T.fs", source ] { Core.defaultOptions with DuplicatesInTests = true }
            let found = r.Abstractions |> Option.defaultValue [] |> List.map _.Pattern
            Check.isTrue (found |> List.exists (fun p -> p.Contains "failtestf")) $"%A{found}"
        }
        test "F#: a let! stays inside its computation expression" {
            let files =
                [ "src/A.fs",
                  "module A\n\n"
                  + String.concat "" [ for f, builder in [ "one", "async"; "two", "task"; "three", "backgroundTask" ] ->
                                           $"let {f} () =\n    {builder} {{\n        let! x = Store.load \"{f}\"\n        Log.write (\"system\", x.Trim (), Ready.Now, Level.High)\n    }}\n\n" ] ]
            let found = patterns Map.empty files
            Check.isNonEmpty found ""
            for p in found do
                Check.isFalse (p.StartsWith "let!") p
        }
        test "terms are dropped once searched, and not kept when the search is off" {
            for on in [ true; false ] do
                let r = Core.analyzeFiles [ "src/A.cs", cs "A" [ "M", "", "Use(1);" ] ] { Core.defaultOptions with Abstractions = on }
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
            Check.stringContains md "patterns of at least 8 nodes with at most 4 parameters." ""
            Check.stringContains md "| Abstraction opportunities | 0 |" ""
            Check.stringContains md "parameters.\n\n_none_\n" ""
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
    ]

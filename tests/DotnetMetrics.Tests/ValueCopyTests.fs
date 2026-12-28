/// F# values that hold code are compared for copies, and counted nowhere else.
module DotnetMetrics.Tests.ValueCopyTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private analyzeWith inTests source =
    Core.analyzeFiles [ "src/M.fs", source ] { Core.defaultOptions with IncludeTests = inTests }

let private analyze = analyzeWith false

let private versionBody =
    """
    let attrs = System.Reflection.Assembly.GetExecutingAssembly().GetCustomAttributes(false)
    attrs
    |> Seq.pick (fun a -> match a with | :? System.Reflection.AssemblyInformationalVersionAttribute as i -> Some i.InformationalVersion | _ -> None)
"""

let private names (places: Place list) = places |> List.map _.Name |> List.sort

let private repeated (r: AnalysisResult) = r.RepeatedBodies |> List.map (fun g -> names g.Definitions)

let private cloned (r: AnalysisResult) = r.Clones |> List.map _.Place |> names

let private near (r: AnalysisResult) = r.Duplicates |> List.map (fun d -> names [ d.A; d.B ])

let private foundEverywhere r pair message =
    Check.equal (repeated r) [ pair ] $"{message}: repeated bodies"
    Check.equal (cloned r) pair $"{message}: clones"
    Check.equal (near r) [ pair ] $"{message}: near-duplicates"

let private valueNames source = (fsharp source).Values |> List.map _.SimpleName

let private holdsCode body = not (valueNames $"module M\nlet v = {body}\n").IsEmpty

/// Everything a summary counts but copies.
let private withoutCopies (s: Summary) =
    { s with
        Duplicates = 0
        Abstractions = None
        SharedRuns = None
        Clones = 0
        CloneFamilies = 0
        RepeatedBodies = 0
        QualifiersDifferBodies = 0
        FieldRenamedBodies = 0
        ParameterizedBodies = 0 }

[<Tests>]
let tests =
    testList "copies in F# values" [
        test "two values with the same body are found by every copy search" {
            let r = analyze $"module M\nlet paketVersion ={versionBody}let otherVersion ={versionBody}"
            foundEverywhere r [ "M.otherVersion"; "M.paketVersion" ] "values"
            Check.equal (r.SharedRuns |> Option.map List.length) (Some 1) "and their statements are a shared run"
        }
        test "a value and a function with the same body are copies of each other" {
            let r = analyze $"module M\nlet paketVersion ={versionBody}let otherVersion () ={versionBody}"
            foundEverywhere r [ "M.otherVersion"; "M.paketVersion" ] "value and function"
        }
        test "values and functions alike but for the call they make are parameterized bodies" {
            let body call = $"\n    let stock = {call} 1\n    if stock > 10 then stock * 2 + stock * 3 else stock - 4 + stock * 5\n"
            let apples, pears, plums = body "countApples", body "countPears", body "countPlums"
            let r = analyze $"module M\nlet apples ={apples}let pears ={pears}let plums () ={plums}"
            let calls = r.ParameterizedBodies |> List.map (fun g -> g.Instances |> List.map (fun i -> i.Definition.Name, i.Calls) |> List.sort)
            Check.equal calls [ [ "M.apples", [ "countApples" ]; "M.pears", [ "countPears" ]; "M.plums", [ "countPlums" ] ] ] ""
        }
        test "values that only pipe into one call aren't parameterized bodies" {
            let given = List.replicate 14 "stock" |> String.concat ", "
            let r = analyze $"module M\nlet apples = ({given}) |> countApples\nlet pears = ({given}) |> countPears\n"
            Check.isEmpty r.ParameterizedBodies ""
        }
        test "a value holds code when it has steps of its own" {
            for body in
                [ "(let a = f 1 in a + a)"
                  "if ready then 1 else 2"
                  "match x with Some y -> y | None -> 0"
                  "try f 1 with _ -> 0"
                  "(start (); 1)"
                  "register (fun x -> x + 1)"
                  "register _.Name"
                  "Settings.Default |> load"
                  "File.ReadAllText \"a.txt\" |> parse"
                  "[ first; second ] |> List.concat"
                  "[ Guid.NewGuid () ] |> set"
                  "[ Country.Sweden ] |> List.map (fun c -> c.Code)"
                  "[ Environment.GetEnvironmentVariable \"HOME\"; Environment.GetEnvironmentVariable \"USERPROFILE\" ] |> List.tryHead"
                  "lazy (names |> load)"
                  "async { return 1 }"
                  "{ new System.IDisposable with member _.Dispose () = () }"
                  "split >> trim"
                  "names |> List.map trim"
                  "[ 1; 2 ] |> List.map (fun x -> x + 1)"
                  "[ for i in 1 .. 3 -> i ]"
                  "[ 1; (if ready then 1 else 2) ]" ] do
                Check.isTrue (holdsCode body) body
        }
        test "data is no code" {
            for body in
                [ "1"
                  "\"text\""
                  "other"
                  "System.Environment.NewLine"
                  "[ 1; 2; 3 ]"
                  "[\n    \"a\", 1\n    \"b\", 2\n  ]"
                  "{ Name = \"a\"; Sizes = [ 1; 2 ] }"
                  "[ { Name = \"a\" }; { Name = \"b\" } ]"
                  "set [ \"a\"; \"b\" ]"
                  "Regex (\"[a-z]+\", RegexOptions.Compiled)"
                  "Some (Circle 1.0)"
                  "\"6b20162e\" |> Guid.Parse |> OrgId"
                  "[ \"a\", 1; \"b\", 2 ] |> Map.ofList |> Some"
                  "-1 |> Some"
                  "[ Country.Sweden; Country.Norway ] |> Set.ofList"
                  "[ OrderId 1; OrderId 2 ] |> set"
                  "[ \"6b20162e\" |> Guid.Parse |> OrgId; \"1e6961fe\" |> Guid.Parse |> OrgId ] |> set" ] do
                Check.isFalse (holdsCode body) body
        }
        test "a pipe from one constant is data in a table and code by itself" {
            for body in
                [ "[ OrderId 1 |> Some; OrderId 2 |> Some ] |> set"
                  "[ Country.Sweden |> Some; Country.Norway |> Some ] |> set"
                  "Set.ofList [ OrderId 1 |> Some ]"
                  "{ Id = OrderId 1 |> Some } |> Order" ] do
                Check.isFalse (holdsCode body) body
            for body in
                [ "OrderId 1 |> Some"
                  "[ first |> Some; second |> Some ] |> set"
                  "[ OrderId 1 |> Option.map (fun x -> x) ] |> set"
                  "[ File.ReadAllText \"a.txt\" |> Some ] |> set" ] do
                Check.isTrue (holdsCode body) body
        }
        test "a local with the value's own name is a local" {
            let body = "\n    let client = new HttpClient ()\n    client.Timeout <- seconds 30\n    client.BaseAddress <- find 1 2 3\n    client\n"
            Check.equal (repeated (analyze $"module M\nlet client ={body}let other ={body}")) [ [ "M.client"; "M.other" ] ] ""
        }
        test "a value made from an earlier one of its name reads that one" {
            let body name = $" {name} |> Seq.map (fun x -> x + 1) |> Seq.filter (fun x -> x > 2) |> Seq.toList\n"
            let apples, pears = body "apples", body "pears"
            Check.isEmpty (repeated (analyze $"module M\nlet apples ={apples}let pears ={pears}")) ""
        }
        test "copied tables of constants aren't reported" {
            let rows = [ for i in 1 .. 20 -> $"    {{ Name = \"n{i}\"; Id = \"i{i}\" |> Guid.Parse; Size = {i} }}" ] |> String.concat "\n"
            let r = analyze $"module M\nlet a = [\n{rows}\n  ]\nlet b = [\n{rows}\n  ]\n"
            Check.isEmpty (repeated r) "repeated bodies"
            Check.isEmpty (cloned r) "clones"
            Check.isEmpty (near r) "near-duplicates"
        }
        test "a type's let values are compared, its do blocks not" {
            let source =
                "module M\ntype A (port: int, host: string) =\n    let url = [ host; string port ] |> String.concat \":\"\n    do printfn \"%s\" (host |> trim |> lower)\ntype B (door: int, house: string) =\n    let address = [ house; string door ] |> String.concat \":\"\n    do printfn \"%s\" (house |> trim |> lower)\n"
            Check.equal (valueNames source) [ "url"; "address" ] ""
            let groups = (analyze source).RepeatedBodies |> List.map (fun g -> g.Match, names g.Definitions)
            Check.equal groups [ FieldsRenamed, [ "M.A.url"; "M.B.address" ] ] "by the fields they read"
        }
        test "a value that binds a pattern goes by the names it binds" {
            Check.equal (valueNames "module M\nlet low, high = names |> split\nlet (first: int), _ = names |> split\n") [ "low, high"; "first" ] ""
            Check.equal (valueNames "module M\nlet Low, High = names |> split\nlet (A x, B y) = names |> split\n") [ "Low, High"; "x, y" ] "capitalized names, but no union cases"
        }
        test "values change no count or finding" {
            let functions = "module M\nlet run x = if x > 0 then 1 else 2\nlet private step x = run x + 1\n"
            let body = "    let go n = if n > 0 then step n else 0\n    names |> List.map go |> List.sum\n"
            let source = $"{functions}let total =\n{body}let private again =\n{body}"
            let f = fsharp source
            Check.equal (f.Values |> List.map _.SimpleName) [ "total"; "again" ] ""
            Check.equal (f.Functions |> List.map _.SimpleName) [ "run"; "step"; "go"; "go" ] "the helpers in them are still functions"
            Check.equal f.Cyclomatic (2 + 1 + 2 + 2) "nor in the file's complexity"
            let r = analyze source
            Check.isNonEmpty r.RepeatedBodies "the values are compared"
            let unread = { f with Values = [] }
            let counted (f: FileMetrics) = Core.summarize [ f ] 0 0 None None 0 0 [] 0 r.Tests r.Lints.Length
            Check.equal (withoutCopies r.Summary) (withoutCopies (counted unread)) ""
            Check.isEmpty (r.Cleanup.UnusedPrivate |> List.filter (fun c -> c.Name.Contains "again")) "an unused value isn't cleanup"
        }
        test "a value of tests is not compared beside its tests" {
            let source =
                $"module M\nopen Expecto\n[<Tests>]\nlet a = testList \"a\" [ test \"one\" {{\n{versionBody}    }} ]\n[<Tests>]\nlet b = testList \"b\" [ test \"two\" {{\n{versionBody}    }} ]\n"
            Check.isEmpty (valueNames source) ""
            let r = analyzeWith true source
            Check.equal (repeated r) [ [ "M.a.one"; "M.b.two" ] ] "the tests only"
            Check.isEmpty (repeated (analyze source)) "and only with IncludeTests"
        }
        test "values that make tests without being read as tests are test code" {
            let list name = $"let {name} = testList \"x\" [ test \"t\" {{\n{versionBody}    }} ]\n"
            let unmarked = "module M\nopen Expecto\n" + list "orders" + list "billing"
            Check.isEmpty (repeated (analyze unmarked)) "left out by default"
            let r = analyzeWith true unmarked
            Check.equal (repeated r) [ [ "M.billing"; "M.orders" ] ] "compared with IncludeTests"
            Check.isTrue (r.RepeatedBodies.Head.Definitions |> List.forall (Report.isTestPlace r)) "and marked as tests"
        }
        test "a marked value none of whose tests is a unit is compared as test code" {
            let list name = $"[<Tests>]\nlet {name} =\n    cases\n    |> List.map (fun c -> testCase c.Name (fun () -> Expect.equal (Orders.total c.Order) c.Total \"total\"))\n    |> testList \"x\"\n"
            let source = "module M\nopen Expecto\n" + list "orders" + list "billing"
            Check.isEmpty (repeated (analyze source)) "left out by default"
            let r = analyzeWith true source
            Check.equal (repeated r) [ [ "M.billing"; "M.orders" ] ] "compared with IncludeTests"
            Check.isEmpty r.Tests.Cases "though none of its tests is read"
        }
        test "a local named like a test form makes no tests" {
            let source = "module M\nopen Expecto\nlet a = names |> List.map (fun test -> Orders.load test)\nlet b = names |> List.map (fun test -> Orders.load test)\n"
            Check.equal ((fsharp source).Values |> List.map _.Kind) [ "value"; "value" ] ""
        }
        test "values in test files follow IncludeTests" {
            let files = [ "tests/A.fs", $"module A\nlet version ={versionBody}"; "tests/B.fs", $"module B\nlet version ={versionBody}" ]
            Check.isEmpty (repeated (Core.analyzeFiles files Core.defaultOptions)) "left out by default"
            let r = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = true }
            foundEverywhere r [ "A.version"; "B.version" ] "with IncludeTests"
            Check.isEmpty r.Tests.Cases "though they are no tests"
        }
    ]

/// What clone detection finds on outside fixtures, kept as a baseline: a
/// change to Clones or the adapters that finds more or less shows up here.
/// Each source is credited in its folder and in docs/references.md.
module DotnetMetrics.Tests.CloneBaselineTests

open System
open System.IO
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private fixtures = Path.Combine (AppContext.BaseDirectory, "Fixtures", "Clones")

let private clonesWith window (paths: string list) =
    let loaded = [ for p in paths -> p, File.ReadAllText (Path.Combine (fixtures, p)) ]
    let options = { Core.defaultOptions with Thresholds = Map [ "clones", Map [ "window-tokens", float window ] ] }
    (Core.analyzeFiles loaded options).Clones

let private clonesOf paths = clonesWith Clones.window paths

let private paired (clones: Clone list) a b =
    clones |> List.exists (fun c -> c.Place.Path = a && c.Partners |> List.exists (fun p -> p.Place.Path = b))

/// Roy, Cordy and Koschke (2009), Figure 2: the sixteen copy-and-edit
/// scenarios of sumProd, Types 1 to 4. An ideal detector pairs every one with
/// the original.
let private scenarios =
    [ "S1a"; "S1b"; "S1c"; "S2a"; "S2b"; "S2c"; "S2d"; "S3a"; "S3b"; "S3c"; "S3d"; "S3e"; "S4a"; "S4b"; "S4c"; "S4d" ]

let private foundScenariosWith window language extension =
    scenarios
    |> List.filter (fun s ->
        let original = $"editing-scenarios/{language}/Original.{extension}"
        let copy = $"editing-scenarios/{language}/{s}.{extension}"
        paired (clonesWith window [ original; copy ]) original copy)

let private foundScenarios language extension = foundScenariosWith Clones.window language extension

/// The scenarios whose copy near-duplicate detection pairs with the original, at the default settings.
let private nearDuplicateScenarios language extension =
    scenarios
    |> List.filter (fun s ->
        let original = $"editing-scenarios/{language}/Original.{extension}"
        let copy = $"editing-scenarios/{language}/{s}.{extension}"
        let loaded = [ for p in [ original; copy ] -> p, File.ReadAllText (Path.Combine (fixtures, p)) ]
        (Core.analyzeFiles loaded Core.defaultOptions).Duplicates
        |> List.exists (fun d -> set [ d.A.Path; d.B.Path ] = set [ original; copy ]))

/// Each pair and whether it is reported. ignore-demo's files share only a
/// licence comment. Three renames One's names inconsistently, which jscpd's
/// consistent mode rejects; locals numbered across each window tell them apart.
let private jscpdPairs =
    [ "clike/file1.cs", "clike/file2.cs", true
      "vb/file1.vb", "vb/file2.vb", true
      "mllike/file1.fs", "mllike/file2.fs", true
      "type2-demo/consistent/csharp/One.cs", "type2-demo/consistent/csharp/Two.cs", true
      "type2-demo/consistent/csharp/One.cs", "type2-demo/consistent/csharp/Three.cs", false
      "similarity-demo/languages/Shelf.cs", "similarity-demo/languages/Stock.cs", true
      "ignore-demo/regex/Invoice.cs", "ignore-demo/regex/Order.cs", false ]

[<Tests>]
let tests =
    testList
        "clone baseline"
        [ test "editing scenarios found in C#" {
              Check.equal (foundScenarios "csharp" "cs") (scenarios |> List.filter (fun s -> s <> "S4d")) "see editing-scenarios/README.md"
          }
          test "editing scenarios found in VB" {
              Check.equal (foundScenarios "vb" "vb") [ "S1a"; "S1b"; "S1c"; "S2a"; "S2b"; "S2c"; "S2d"; "S3a"; "S3b"; "S3c"; "S3d"; "S4a"; "S4c" ] "see editing-scenarios/README.md"
          }
          test "editing scenarios found in F#" {
              Check.equal (foundScenarios "fsharp" "fs") [ "S1a"; "S1b"; "S1c"; "S2a"; "S2b"; "S2d"; "S3a"; "S3b"; "S3c"; "S3d"; "S4a"; "S4c" ] "see editing-scenarios/README.md"
          }
          test "a window of 12 finds more of them" {
              Check.equal (foundScenariosWith 12 "csharp" "cs") scenarios "C#"
              Check.equal (foundScenariosWith 12 "vb" "vb") scenarios "VB"
              Check.equal (foundScenariosWith 12 "fsharp" "fs") (scenarios |> List.filter (fun s -> s <> "S2c")) "F#"
          }
          test "near-duplicates find every editing scenario in C# and F#" {
              Check.equal (nearDuplicateScenarios "csharp" "cs") scenarios "C#"
              Check.equal (nearDuplicateScenarios "fsharp" "fs") scenarios "F#, under min-tokens-fsharp"
          }
          test "near-duplicates find all but S3(d) in VB, whose copy is 37 tokens" {
              Check.equal (nearDuplicateScenarios "vb" "vb") (scenarios |> List.filter (fun s -> s <> "S3d")) ""
          }
          test "jscpd pairs found" {
              for a, b, expected in jscpdPairs do
                  let a, b = "jscpd/" + a, "jscpd/" + b
                  Check.equal (paired (clonesOf [ a; b ]) a b) expected $"{a} and {b}"
          } ]

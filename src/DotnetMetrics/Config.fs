/// The optional project config, .dotnet-metrics.json in the analyzed directory:
///
///   { "exclude": ["vendor/**", "**/Generated/*"],
///     "testPaths": ["test", "**/*.Tests"],
///     "apiNamespaces": ["My.Lib", "My.Lib.Api.*"],
///     "apiPaths": ["src/My.Lib/Public"],
///     "thresholds": { "cyclomatic": { "warning": 8, "critical": 15 } },
///     "linters": { "missing-docstring": "warning", "empty-catch": "off" },
///     "assertionPatterns": ["*Assert.*", "*.Should*", "Check.*"],
///     "extraTestAttributes": ["SkippableFact"],
///     "trxFolder": "TestResults",
///     "includeTests": true,
///     "semantic": true }
///
/// Every problem is reported at once, not just the first.
module DotnetMetrics.Config

open System.IO
open System.Text.Json
open FSharpPlus

type Config =
    { Exclude: string list
      TestPaths: string list option
      ApiNamespaces: string list
      ApiPaths: string list
      Thresholds: ThresholdOverrides
      Linters: Map<string, string>
      AssertionPatterns: string list option
      ExtraTestAttributes: string list
      /// Where test run results (.trx) are, relative to the analyzed directory.
      TrxFolder: string option
      /// Take test code into near-duplicates, clones, abstractions and unusual files.
      IncludeTests: bool
      /// Type-check the F# and VB projects for what syntax would guess.
      Semantic: bool }

let fileName = ".dotnet-metrics.json"

let empty =
    { Exclude = []
      TestPaths = None
      ApiNamespaces = []
      ApiPaths = []
      Thresholds = Map.empty
      Linters = Map.empty
      AssertionPatterns = None
      ExtraTestAttributes = []
      TrxFolder = None
      IncludeTests = false
      Semantic = false }

/// includeTests' old name, still read.
let private oldIncludeTests = "duplicatesInTests"

let private knownKeys = set [ "exclude"; "testPaths"; "apiNamespaces"; "apiPaths"; "thresholds"; "linters"; "assertionPatterns"; "extraTestAttributes"; "trxFolder"; "includeTests"; oldIncludeTests; "semantic" ]

let private property (root: JsonElement) (key: string) = Option.ofPair (root.TryGetProperty key)

let private stringItem key (e: JsonElement) : Result<string, string list> =
    if e.ValueKind = JsonValueKind.String then Ok (e.GetString ()) else Error [ $"{key} takes a list of strings" ]

let private strings root key : Result<string list option, string list> =
    match property root key with
    | None -> Ok None
    | Some v when v.ValueKind = JsonValueKind.Array ->
        let items: Result<string list, string list> = v.EnumerateArray () |> List.ofSeq |> traverse (stringItem key)
        items |>> Some
    | Some _ -> Error [ $"{key} takes a list of strings" ]

let private text root key : Result<string option, string list> =
    match property root key with
    | None -> Ok None
    | Some v when v.ValueKind = JsonValueKind.String -> Ok (Some (v.GetString ()))
    | Some _ -> Error [ $"{key} takes a string" ]

let private flag root key : Result<bool option, string list> =
    match property root key with
    | None -> Ok None
    | Some v when v.ValueKind = JsonValueKind.True || v.ValueKind = JsonValueKind.False -> Ok (Some (v.GetBoolean ()))
    | Some _ -> Error [ $"{key} takes true or false" ]

/// includeTests, under its name or its old one, not both.
let private includeTests root : Result<bool option, string list> =
    tuple2 <!> flag root "includeTests" <.> flag root oldIncludeTests
    >>= function
        | Some _, Some _ -> Error [ $"includeTests and {oldIncludeTests}, its old name, are both set" ]
        | named, old -> Ok (named <|> old)

let private objectEntries (v: JsonElement) = v.EnumerateObject () |> Seq.map (fun p -> p.Name, p.Value) |> List.ofSeq

let private limitsOf rule (v: JsonElement) : Result<string * Map<string, float>, string list> =
    if v.ValueKind <> JsonValueKind.Object then Error [ $"thresholds.{rule} should be an object, like {{ \"warning\": 8 }}" ]
    else
        let limit (key, x: JsonElement) : Result<string * float, string list> =
            if x.ValueKind = JsonValueKind.Number then Ok (key, x.GetDouble ()) else Error [ $"thresholds.{rule}.{key} should be a number" ]
        let pairs: Result<(string * float) list, string list> = objectEntries v |> traverse limit
        pairs |>> fun ps -> rule, Map.ofList ps

let private thresholds root : Result<ThresholdOverrides, string list> =
    match property root "thresholds" with
    | None -> Ok Map.empty
    | Some v when v.ValueKind = JsonValueKind.Object ->
        let rules: Result<(string * Map<string, float>) list, string list> = objectEntries v |> traverse (uncurry limitsOf)
        rules
        >>= fun rules ->
            let own = Map.ofList rules
            match Thresholds.problems own with
            | [] -> Ok own
            | ps -> Error (ps |> List.map (fun p -> "thresholds: " + p))
    | Some _ -> Error [ "thresholds should be an object" ]

let private linters root : Result<Map<string, string>, string list> =
    match property root "linters" with
    | None -> Ok Map.empty
    | Some v when v.ValueKind = JsonValueKind.Object ->
        let level (rule, x: JsonElement) : Result<string * string, string list> =
            if x.ValueKind = JsonValueKind.String then Ok (rule, x.GetString ()) else Error [ $"linters.{rule} should be a level string" ]
        let pairs: Result<(string * string) list, string list> = objectEntries v |> traverse level
        pairs
        >>= fun pairs ->
            let own = Map.ofList pairs
            match Lint.configProblems own with
            | [] -> Ok own
            | ps -> Error ps
    | Some _ -> Error [ "linters should be an object" ]

let private keys (root: JsonElement) : Result<unit, string list> =
    match objectEntries root |> List.map fst |> List.filter (knownKeys.Contains >> not) with
    | [] -> Ok ()
    | unknown -> Error [ "unknown keys: " + intercalate ", " unknown ]

/// The config in a JSON document, or every problem with it.
let validate (root: JsonElement) : Result<Config, string list> =
    if root.ValueKind <> JsonValueKind.Object then Error [ "it should be an object" ]
    else
        zapp {
            let! () = keys root
            and! exclude = strings root "exclude"
            and! testPaths = strings root "testPaths"
            and! apiNamespaces = strings root "apiNamespaces"
            and! apiPaths = strings root "apiPaths"
            and! limits = thresholds root
            and! levels = linters root
            and! assertionPatterns = strings root "assertionPatterns"
            and! extraTestAttributes = strings root "extraTestAttributes"
            and! trxFolder = text root "trxFolder"
            and! includeTests = includeTests root
            and! semantic = flag root "semantic"
            return
                { Exclude = defaultArg exclude []
                  TestPaths = testPaths
                  ApiNamespaces = defaultArg apiNamespaces []
                  ApiPaths = defaultArg apiPaths []
                  Thresholds = limits
                  Linters = levels
                  AssertionPatterns = assertionPatterns
                  ExtraTestAttributes = defaultArg extraTestAttributes []
                  TrxFolder = trxFolder
                  IncludeTests = defaultArg includeTests false
                  Semantic = defaultArg semantic false }
        }

let parse (path: string) : Result<Config, string> =
    try
        use doc = JsonDocument.Parse (File.ReadAllText path, JsonDocumentOptions (CommentHandling = JsonCommentHandling.Skip, AllowTrailingCommas = true))
        validate doc.RootElement |> Result.mapError (fun ps -> path + ": " + intercalate "; " ps)
    with :? JsonException as e -> Error (path + ": " + e.Message)

/// The named file, which has to exist, else the one in dir if there is one.
let load (dir: string) (named: string option) =
    match named with
    | Some file when File.Exists file -> parse file
    | Some file -> Error ("no such config file: " + file)
    | None ->
        let file = Path.Combine (dir, fileName)
        if File.Exists file then parse file else Ok empty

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
      Linters: Map<LintRule, LintLevel>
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

/// What read makes of key's value, or what key takes when the value's kind does not fit.
let private optional fits takes (read: JsonElement -> Result<'T, string list>) root key : Result<'T option, string list> =
    property root key |> traverse (fun v -> if fits v.ValueKind then read v else Error [ $"{key} takes {takes}" ])

let private strings root key : Result<string list option, string list> =
    optional ((=) JsonValueKind.Array) "a list of strings" (fun v -> v.EnumerateArray () |> List.ofSeq |> traverse (stringItem key)) root key

let private text root key : Result<string option, string list> =
    optional ((=) JsonValueKind.String) "a string" (fun v -> Ok (v.GetString ())) root key

let private flag root key : Result<bool option, string list> =
    optional (fun kind -> kind = JsonValueKind.True || kind = JsonValueKind.False) "true or false" (fun v -> Ok (v.GetBoolean ())) root key

/// includeTests, under its name or its old one, not both.
let private includeTests root : Result<bool option, string list> =
    tuple2 <!> flag root "includeTests" <.> flag root oldIncludeTests
    >>= function
        | Some _, Some _ -> Error [ $"includeTests and {oldIncludeTests}, its old name, are both set" ]
        | named, old -> Ok (named <|> old)

let private objectEntries (v: JsonElement) = v.EnumerateObject () |> Seq.map (fun p -> p.Name, p.Value) |> List.ofSeq

/// What read makes of each entry of an object, or problem when v isn't one.
let private entries problem (read: string -> JsonElement -> Result<'T, string list>) (v: JsonElement) : Result<Map<string, 'T>, string list> =
    if v.ValueKind <> JsonValueKind.Object then Error [ problem ]
    else objectEntries v |> traverse (fun (key, x) -> read key x |>> tuple2 key) |>> Map.ofList

let private limitsOf rule : JsonElement -> Result<Map<string, float>, string list> =
    entries $"thresholds.{rule} should be an object, like {{ \"warning\": 8 }}" (fun key x ->
        if x.ValueKind = JsonValueKind.Number then Ok (x.GetDouble ()) else Error [ $"thresholds.{rule}.{key} should be a number" ])

let private thresholds root : Result<ThresholdOverrides, string list> =
    property root "thresholds"
    |> option (entries "thresholds should be an object" limitsOf) (Ok Map.empty)
    >>= fun own ->
        match Thresholds.problems own with
        | [] -> Ok own
        | ps -> Error (ps |> List.map (fun p -> "thresholds: " + p))

let private levelOf rule (x: JsonElement) : Result<string, string list> =
    if x.ValueKind = JsonValueKind.String then Ok (x.GetString ()) else Error [ $"linters.{rule} should be a level string" ]

let private linters root : Result<Map<LintRule, LintLevel>, string list> =
    property root "linters" |> option (entries "linters should be an object" levelOf) (Ok Map.empty) >>= Lint.parseLevels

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

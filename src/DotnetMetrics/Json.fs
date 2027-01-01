/// The JSON report, for tools and LLMs: what to act on, in a shape that stays
/// put. Keys are snake_case and always present; schema_version goes up once
/// in a release that changes the shape: 0.3.0 and earlier write 2. The report is
/// also what --baseline reads back.
module DotnetMetrics.Json

open System
open System.IO
open System.Text.Json

let schemaVersion = 3

/// A JSON value whose objects and arrays are written as they are walked, so
/// a large report is never held whole.
type private Node =
    | Null
    | Number of float
    | Integer of int
    | Str of string
    | Bool of bool
    | Obj of (string * Node) seq
    | Arr of Node seq

let rec private write (w: Utf8JsonWriter) =
    function
    | Null -> w.WriteNullValue ()
    | Number x -> w.WriteNumberValue x
    | Integer x -> w.WriteNumberValue x
    | Str null -> w.WriteNullValue ()
    | Str s -> w.WriteStringValue s
    | Bool b -> w.WriteBooleanValue b
    | Obj pairs ->
        w.WriteStartObject ()
        for k, v in pairs do
            w.WritePropertyName k
            write w v
        w.WriteEndObject ()
    | Arr xs ->
        w.WriteStartArray ()
        for x in xs do
            write w x
            if w.BytesPending > 65536 then w.Flush ()
        w.WriteEndArray ()

let private num (x: float) = if Double.IsNaN x || Double.IsInfinity x then Null else Number (Math.Round (x, 3))

let private optNum = Option.map num >> Option.defaultValue Null
let private int' (x: int) = Integer x
let private optInt = Option.map int' >> Option.defaultValue Null
let private str (s: string) = Str s
let private optStr = Option.map str >> Option.defaultValue Null
let private bool' (b: bool) = Bool b
let private snake (s: string) = s.Replace ('-', '_')

let private obj (pairs: (string * Node) list) = Obj pairs

let private arr (xs: Node seq) = Arr xs

let private summary (r: AnalysisResult) =
    let s = r.Summary
    let severity b = r.Queue |> List.filter (fun e -> e.Severity = b) |> List.length
    obj [ "critical", int' (severity Critical)
          "warnings", int' (severity Warning)
          "files", int' s.Files
          "files_not_analyzed", int' s.Unreadable
          "loc", int' s.Loc
          "sloc", int' s.Sloc
          "cloc", int' s.Cloc
          "functions", int' s.Functions
          "cyclomatic_total", int' s.Cyclomatic
          "cyclomatic_avg", optNum s.AvgCyclomatic
          "cognitive_total", int' s.Cognitive
          "maintainability_avg", optNum s.AvgMaintainability
          "instability_avg", optNum s.AvgInstability
          "entropy_avg", optNum s.AvgEntropy
          "redundancy_avg", optNum s.AvgRedundancy
          "duplicates", int' s.Duplicates
          "abstractions", optInt s.Abstractions
          "shared_runs", optInt s.SharedRuns
          "clones", int' s.Clones
          "clone_families", int' s.CloneFamilies
          "repeated_bodies", int' s.RepeatedBodies
          "qualifiers_differ_bodies", int' s.QualifiersDifferBodies
          "field_renamed_bodies", int' s.FieldRenamedBodies
          "parameterized_bodies", int' s.ParameterizedBodies
          "tests", int' s.Tests
          "test_files", int' s.TestFiles
          "similar_tests", int' s.SimilarTests
          "lints", int' s.Lints ]

let private metricKeys =
    List.map QueueMetric.Checked FunctionRule.All @ [ QueueMetric.FanIn; QueueMetric.FanOut; QueueMetric.Reach ]

let private finding i (e: QueueEntry) =
    let metrics =
        if e.Kind = QueueKind.File then Null
        else obj (metricKeys |> List.map (fun k -> snake k.Key, optNum (Queue.metric k e)))
    obj [ "rank", int' (i + 1)
          "severity", str (Rules.bandName e.Severity)
          "kind", str e.Kind.Label
          "name", str e.Name
          "path", str e.Path
          "line", int' e.Line
          "end_line", int' e.EndLine
          "changes", optInt e.Changes
          "score", num e.Score
          "metrics", metrics
          "violations",
          arr (e.Violations |> Seq.map (fun v -> obj [ "rule", str v.Rule.Key; "value", num v.Value; "limit", num v.Limit; "band", str (Rules.bandName v.Band) ]))
          "actions", arr (e.Actions |> Seq.map str) ]

let private namedPlace (path: string) (name: string) (line: int) = obj [ "path", str path; "name", str name; "line", int' line ]

let private spanFields (p: Place) = [ "path", str p.Path; "name", str p.Name; "line", int' p.Line; "end_line", int' p.EndLine ]

let private span (p: Place) = obj (spanFields p)

let private lineRanges (ranges: LineRange list) =
    arr (ranges |> Seq.map (fun r -> obj [ "line", int' r.FromLine; "end_line", int' r.ToLine ]))

/// A definition copy detection found, with whether it is test code.
let private copySpan isTest (p: Place) =
    obj (spanFields p @ [ "test", bool' (isTest p) ])

let private abstractions isTest (found: Abstraction list option) =
    match found with
    | None -> Null
    | Some found ->
        arr (found |> Seq.map (fun a ->
            obj [ "pattern", str a.Pattern; "size", int' a.Size; "arity", int' a.Arity; "uses", int' a.Uses; "saving", int' a.Saving
                  "sites", arr (a.Sites |> Seq.map (copySpan isTest)) ]))

let private cloneMember isTest (m: CloneMember) =
    obj [ "definition", copySpan isTest m.Definition; "lines", lineRanges m.Lines ]

/// Each clone, with JSON pointers to its matches in the report.
let private clones isTest (matches: CloneMatch list) (found: Clone list) =
    let at =
        matches
        |> Seq.indexed
        |> Seq.collect (fun (i, m) -> Seq.append m.Definitions m.Others |> Seq.map (fun d -> d.Definition, i))
        |> Seq.groupBy fst
        |> dict
    arr (found |> Seq.map (fun c ->
        obj [ "definition", copySpan isTest c.Place
              "language", str c.Language.Id
              "density", num c.Density
              "cloned_windows", int' c.ClonedWindows
              "total_windows", int' c.TotalWindows
              "partner_count", int' c.Partners.Length
              "matches", arr (at[c.Place] |> Seq.map (fun (_, i) -> obj [ "$ref", str $"#/clone_matches/{i}" ])) ]))

/// A member with its columns, which tell whether one contains another on the same line.
let private matchMember isTest (m: CloneMember) =
    let p = m.Definition
    obj [ "definition", obj (spanFields p @ [ "column", int' p.Column; "end_column", int' p.EndColumn; "test", bool' (isTest p) ])
          "lines", lineRanges m.Lines ]

let private cloneMatch isTest (m: CloneMatch) =
    obj [ "shared_windows", int' m.SharedWindows
          "entropy", num m.Entropy
          "definitions", arr (m.Definitions |> Seq.map (matchMember isTest))
          "others", arr (m.Others |> Seq.map (matchMember isTest)) ]

let private cloneFamily isTest (f: CloneFamily) =
    obj [ "language", str f.Language.Id
          "copied_lines", int' f.CopiedLines
          "pairs", int' f.Pairs
          "definitions", arr (f.Members |> Seq.map (cloneMember isTest)) ]

let private testCase (c: TestCase) =
    obj [ "id", str c.Id
          "path", str c.Place.Path
          "name", str c.Place.Name
          "line", int' c.Place.Line
          "column", int' c.Place.Column
          "end_line", int' c.Place.EndLine
          "language", str c.Language.Id
          "framework", optStr c.Framework
          "traits", arr (c.Traits |> Seq.map str)
          "parameterized", bool' c.Parameterized
          "assertions", arr (c.Assertions |> Seq.map str)
          "skipped", (match c.Skip with None -> Null | Some s -> obj [ "reason", optStr s.Reason ])
          "timeout_ms", optInt c.TimeoutMs
          "source_hash", str c.SourceHash
          "refers", arr (c.Refers |> Seq.map span)
          "history",
          (match c.History with
           | None -> Null
           | Some h -> obj [ "runs", int' h.Runs; "failures", int' h.Failures; "last_failure", optStr h.LastFailure; "median_duration_ms", num h.MedianDurationMs ]) ]

let private testRef (c: TestCase) = obj [ "id", str c.Id; "path", str c.Place.Path; "line", int' c.Place.Line ]

let private tests (t: TestInventory) =
    obj [ "runs", int' t.Runs
          "cases", arr (t.Cases |> Seq.map testCase)
          "similar", arr (t.Similar |> Seq.map (fun s -> obj [ "similarity", num s.Similarity; "a", testRef s.A; "b", testRef s.B ]))
          "unreached", arr (t.Unreached |> Seq.map span) ]

let private fileRow (f: FileMetrics) =
    obj [ "path", str f.Path
          "language", str f.Language.Id
          "namespaces", arr (f.Namespaces |> Seq.map str)
          "loc", int' f.Loc.Loc
          "sloc", int' f.Loc.Sloc
          "cloc", int' f.Loc.Cloc
          "cyclomatic", int' f.Cyclomatic
          "cognitive", int' f.Cognitive
          "maintainability", optNum (f.Maintainability |> Option.map _.WithoutComments)
          "efferent", int' f.Context.Coupling.Efferent
          "afferent", int' f.Context.Coupling.Afferent
          "instability", optNum f.Context.Coupling.Instability
          "instability_band", str f.Context.Coupling.Band.Label
          "changes", optInt f.Context.Changes
          "entropy", num f.Entropy
          "surprisal", optNum f.Context.Surprisal
          "compressed_size", int' f.CompressedSize
          "redundancy", optNum f.Redundancy ]

let private baselineFields (e: QueueEntry) =
    [ "kind", str e.Kind.Label; "name", str e.Name; "path", str e.Path; "line", int' e.Line; "score", num e.Score ]

let private baselineEntry = baselineFields >> obj

let private baselineMove (c: Change) =
    obj (baselineFields c.Entry
         @ [ "before_score", num c.BeforeScore
             "changed", obj (c.Changed |> List.map (fun m -> snake m.Metric.Key, obj [ "before", num m.Before; "after", num m.After ])) ])

let private report (r: AnalysisResult) =
    obj [ "tool", str "dotnet-metrics"
          "schema_version", int' schemaVersion
          "summary", summary r
          "left_out",
          obj [ for kind, counts in [ "generated", r.LeftOut.Generated; "excluded", r.LeftOut.Excluded ] ->
                    kind, obj [ for KeyValue (rule, n) in counts -> rule, int' n ] ]
          "thresholds", obj [ for KeyValue (k, limits) in Thresholds.entries r.Thresholds -> snake k, obj [ for KeyValue (sub, v) in limits -> snake sub, num v ] ]
          "errors", arr (r.Errors |> Seq.map (fun e -> obj [ "path", str e.Path; "error", str e.Error ]))
          "files", arr (r.Files |> List.sortBy _.Path |> Seq.map fileRow)
          "dependencies", arr (r.Edges |> List.sort |> Seq.map (fun (a, b) -> obj [ "from", str a; "to", str b ]))
          "findings", arr (r.Queue |> Seq.mapi finding)
          "hotspots",
          (match r.Churn with
           | None -> Null
           | Some _ -> arr (r.Hotspots |> Seq.map (fun h -> obj [ "path", str h.Path; "changes", int' h.Changes; "complexity", int' h.Complexity; "risk", num h.Risk ])))
          "unusual_changes",
          (match r.UnusualChanges with
           | None -> Null
           | Some found ->
               obj [ "commits", int' found.Examined
                     "changes",
                     arr (found.Unusual |> Seq.map (fun { Commit = c; Z = z } ->
                         obj [ "commit", str c.Sha; "date", str c.Date; "subject", str c.Subject; "delta", num c.Delta; "z", num z; "files", arr (c.Files |> Seq.map str) ])) ])
          "unusual_files", arr (r.UnusualFiles |> Seq.map (fun f -> obj [ "path", str f.Path; "surprisal", num f.Surprisal; "z", num f.Z; "words", int' f.Words; "test", bool' f.Test ]))
          "duplicates_in_tests", bool' r.IncludeTests
          "duplicates",
          (let span = copySpan (Report.isTestPlace r)
           arr (r.Duplicates |> Seq.map (fun d -> obj [ "distance", num d.Distance; "ordered_overlap", optNum d.OrderedOverlap; "a", span d.A; "b", span d.B ])))
          "clones", clones (Report.isTestPlace r) r.CloneMatches r.Clones
          "clone_matches", arr (r.CloneMatches |> Seq.map (cloneMatch (Report.isTestPlace r)))
          "clone_families", arr (r.CloneFamilies |> Seq.map (cloneFamily (Report.isTestPlace r)))
          "repeated_bodies",
          (let span = copySpan (Report.isTestPlace r)
           arr (r.RepeatedBodies |> Seq.map (fun g ->
               obj [ "language", str g.Language.Id; "tokens", int' g.TokenCount; "match", str (Report.bodyMatchKey g.Match)
                     "definitions", arr (g.Definitions |> Seq.map span) ])))
          "parameterized_bodies",
          (let span = copySpan (Report.isTestPlace r)
           arr (r.ParameterizedBodies |> Seq.map (fun g ->
               obj [ "language", str g.Language.Id; "tokens", int' g.TokenCount
                     "varies", arr (Report.varyingKeys g.Varies |> Seq.map str)
                     "instances", arr (g.Instances |> Seq.map (fun s ->
                         obj [ "definition", span s.Definition
                               "calls", arr (s.Calls |> Seq.map str)
                               "types", arr (s.Types |> Seq.map str)
                               "fields", arr (s.Fields |> Seq.map str) ])) ])))
          "abstractions", abstractions (Report.isTestPlace r) r.Abstractions
          "shared_runs", abstractions (Report.isTestPlace r) r.SharedRuns
          "tests", tests r.Tests
          "cleanup",
          obj [ "unused_private", arr (r.Cleanup.UnusedPrivate |> Seq.map (fun c -> namedPlace c.Path c.Name c.Line))
                "unreferenced_public", arr (r.Cleanup.UnusedPublic |> Seq.map (fun c -> namedPlace c.Path c.Name c.Line)) ]
          "lints",
          arr (r.Lints |> Seq.map (fun l ->
              obj [ "path", str l.Path; "line", int' l.Line; "column", int' l.Column; "rule", str l.Rule.Key; "level", str l.Level.Key; "message", str l.Message ]))
          "since_baseline",
          (match r.SinceBaseline with
           | None -> Null
           | Some s ->
               obj [ "fixed", arr (s.Fixed |> Seq.map baselineEntry)
                     "improved", arr (s.Improved |> Seq.map baselineMove)
                     "worse", arr (s.Worse |> Seq.map baselineMove)
                     "new", arr (s.New |> Seq.map baselineEntry)
                     "unchanged", int' s.Unchanged
                     "not_analyzed", arr (s.NotAnalyzed |> Seq.map baselineEntry) ]) ]

let private options = JsonWriterOptions (Indented = true, Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

/// The report, as UTF-8, to a stream.
let writeTo (stream: Stream) (r: AnalysisResult) =
    use w = new Utf8JsonWriter (stream, options)
    write w (report r)

let render (r: AnalysisResult) =
    use stream = new MemoryStream ()
    writeTo stream r
    Text.Encoding.UTF8.GetString (stream.GetBuffer (), 0, int stream.Length)

// --- reading a baseline back ---------------------------------------------

let private bandOf =
    function
    | "critical" -> Critical
    | "warning" -> Warning
    | _ -> Fine

/// A JSON report's findings read back, as --baseline does. Its own module, so
/// that FSharpPlus, for traverse and <!>/<*> on results, is open nowhere else.
module private Findings =
    open Fleece
    open Fleece.SystemTextJson
    open FSharpPlus

    let private byKey = metricKeys |> List.map (fun metric -> metric.Key, metric) |> Map.ofList

    let private baselineMetric (key: string) =
        let name = key.Replace ('_', '-')
        match byKey.TryFind name with
        | Some metric -> metric
        | None -> QueueMetric.UnknownBaselineMetric name

    /// The numbers among a finding's metrics, keyed as the queue keys them.
    let private metrics (o: PropertyList<Encoding>) : ParseResult<(QueueMetric * float) list> =
        match o .@? "metrics" with
        | Ok (Some (JObject m)) ->
            m.Properties
            |> Array.toList
            |> traverse (fun (k: string, v: Encoding) -> (ofJson v: ParseResult<float option>) |>> Option.map (fun x -> baselineMetric k, x))
            |>> List.choose id
        | Ok _ -> Ok []
        | Error e -> Error e

    let private knownKinds =
        [ QueueKind.File
          QueueKind.Definition DefinitionKind.Method
          QueueKind.Definition DefinitionKind.Constructor
          QueueKind.Definition DefinitionKind.Finalizer
          QueueKind.Definition DefinitionKind.Operator
          QueueKind.Definition DefinitionKind.LocalFunction
          QueueKind.Definition DefinitionKind.Property
          QueueKind.Definition DefinitionKind.Indexer
          QueueKind.Definition DefinitionKind.Event
          QueueKind.Definition DefinitionKind.Member
          QueueKind.Definition DefinitionKind.Function
          QueueKind.Definition DefinitionKind.Value
          QueueKind.Definition DefinitionKind.Test ]
        |> List.map (fun kind -> kind.Label, kind)
        |> Map.ofList

    let private baselineKind label =
        match knownKinds.TryFind label with
        | Some kind -> kind
        | None -> QueueKind.UnknownBaselineKind label

    let private entry (json: Encoding) : ParseResult<QueueEntry> =
        match json with
        | JObject o ->
            monad {
                let! kind = o .@ "kind"
                let! name = o .@ "name"
                let! path = o .@ "path"
                let! line = o .@ "line"
                let! endLine = o .@ "end_line"
                let! severity = o .@ "severity"
                let! score = o .@ "score"
                let! metrics = metrics o
                return
                    { Kind = baselineKind kind
                      Name = name
                      Path = path
                      Lines = { FromLine = line; ToLine = endLine }
                      Metrics = metrics
                      Changes = None
                      Violations = []
                      Severity = bandOf severity
                      Actions = []
                      Score = score }
            }
        | x -> Decode.Fail.objExpected x

    let queue (text: string) : Result<QueueEntry list, string> =
        match (ofJsonText text: ParseResult<Encoding>) with
        | Ok (JObject o) ->
            match (o .@ "findings": ParseResult<Encoding list>) >>= traverse entry with
            | Error (PropertyNotFound ("findings", _)) -> Error "no findings in it"
            | found -> found |> Result.mapError string
        | Ok _ -> Error "no findings in it"
        | Error e -> Error (string e)

/// The queue of a JSON report, or why it can't be read as one.
let readQueue (text: string) : Result<QueueEntry list, string> = Findings.queue text

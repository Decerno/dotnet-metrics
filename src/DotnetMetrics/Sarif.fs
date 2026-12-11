/// The report as a SARIF 2.1.0 log, for code scanning in CI: the lint
/// findings, every rule a queue entry broke, and the cleanup candidates as notes.
module DotnetMetrics.Sarif

open System.Text.Json.Nodes

let private helpUri = "https://github.com/jlt-commons/jolt-metrics#metrics"

let private queueRules = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params"; "maintainability"; "hotspot"; "file-lines"; "efferent" ]
let private cleanupRules = [ "unused-private"; "unreferenced-public" ]

let private level =
    function
    | "error" -> "error"
    | "warning" -> "warning"
    | "info" -> "note"
    | _ -> "none"

let private node (x: obj) : JsonNode =
    match x with
    | :? JsonNode as n -> n
    | :? string as s -> JsonValue.Create s
    | :? int as i -> JsonValue.Create i
    | :? bool as b -> JsonValue.Create b
    | _ -> null

let private obj (pairs: (string * obj) list) : JsonNode =
    let o = JsonObject ()
    for k, v in pairs do o[k] <- node v
    o

let private arr (xs: JsonNode seq) = JsonArray (Array.ofSeq xs) :> JsonNode

/// path as a URI reference: relative paths stay relative, rooted ones become file URIs.
let private uri (path: string) =
    let drive (segment: string) = segment.Length = 2 && segment[1] = ':' && System.Char.IsAsciiLetter segment[0]
    let path = path.Replace (System.IO.Path.DirectorySeparatorChar, '/')
    let escaped =
        path.Split '/'
        |> Array.mapi (fun i s -> if i = 0 && drive s then s else System.Uri.EscapeDataString s)
        |> String.concat "/"
    if path.StartsWith "/" then "file://" + escaped
    elif System.IO.Path.IsPathRooted path then "file:///" + escaped
    else escaped

let private location (path: string) line (column: int option) (endLine: int option) =
    let region = [ "startLine", box (max 1 line) ] @ (column |> Option.map (fun c -> "startColumn", box c) |> Option.toList) @ (endLine |> Option.map (fun e -> "endLine", box e) |> Option.toList)
    arr [ obj [ "physicalLocation", box (obj [ "artifactLocation", box (obj [ "uri", box (uri path) ]); "region", box (obj region) ]) ] ]

let private result (rule: string) (lvl: string) (text: string) locations =
    obj [ "ruleId", box rule; "level", box lvl; "message", box (obj [ "text", box text ]); "locations", box locations ]

let report (r: AnalysisResult) =
    let rules =
        (Lint.rules
         |> List.map (fun rule ->
             obj [ "id", box rule.Id
                   "helpUri", box helpUri
                   "defaultConfiguration", box (obj [ "enabled", box (rule.Level <> "off"); "level", box (level rule.Level) ]) ]))
        @ ((queueRules @ cleanupRules) |> List.map (fun id -> obj [ "id", box id; "helpUri", box helpUri ]))
    let results =
        (r.Lints |> List.map (fun l -> result l.Rule (level l.Level) l.Message (location l.Path l.Line (Some l.Column) None)))
        @ [ for e in r.Queue do
                for v in e.Violations do
                    let lvl = if v.Band = Critical then "error" else "warning"
                    yield result v.Rule lvl $"{e.Name}: {v.Rule} is {Report.fmt v.Value}, limit {Report.fmt v.Limit}" (location e.Path e.Line None (Some e.EndLine)) ]
        @ (r.Cleanup.UnusedPrivate |> List.map (fun c -> result "unused-private" "note" ("Unused private method: " + c.Name) (location c.Path c.Line None None)))
        @ (r.Cleanup.UnusedPublic |> List.map (fun c -> result "unreferenced-public" "note" ("Unreferenced public method: " + c.Name) (location c.Path c.Line None None)))
    obj [ "version", box "2.1.0"
          "$schema", box "https://docs.oasis-open.org/sarif/sarif/v2.1.0/errata01/os/schemas/sarif-schema-2.1.0.json"
          "runs",
          box (arr [ obj [ "tool", box (obj [ "driver", box (obj [ "name", box "dotnet-metrics"; "informationUri", box helpUri; "rules", box (arr rules) ]) ])
                           "results", box (arr results) ] ]) ]

let render r =
    (report r).ToJsonString (System.Text.Json.JsonSerializerOptions (WriteIndented = true))

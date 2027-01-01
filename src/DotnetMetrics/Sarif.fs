/// The report as a SARIF 2.1.0 log, for code scanning in CI: the lint
/// findings, every rule a queue entry broke, and the cleanup candidates as notes.
module DotnetMetrics.Sarif

open System.Text.Json
open Fleece
open Fleece.SystemTextJson

let private helpUri = "https://github.com/jlt-commons/jolt-metrics#metrics"

let private queueRules =
    List.map (fun (rule: FunctionRule) -> rule.Key) FunctionRule.All
    @ [ QueueRule.Hotspot.Key; QueueRule.FileLines.Key; QueueRule.Efferent.Key ]
let private cleanupRules = [ "unused-private"; "unreferenced-public" ]

let private level =
    function
    | LintLevel.Error -> "error"
    | LintLevel.Warning -> "warning"
    | LintLevel.Info -> "note"
    | LintLevel.Off -> "none"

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

let private location (path: string) line (column: int option) (endLine: int option) : Encoding list =
    let region: Encoding = jobj [ "startLine" .= max 1 line; "startColumn" .=? column; "endLine" .=? endLine ]
    let artifact: Encoding = jobj [ "uri" .= uri path ]
    [ jobj [ "physicalLocation" .= (jobj [ "artifactLocation" .= artifact; "region" .= region ]: Encoding) ] ]

let private result (rule: string) (lvl: string) (text: string) (locations: Encoding list) : Encoding =
    jobj [ "ruleId" .= rule; "level" .= lvl; "message" .= (jobj [ "text" .= text ]: Encoding); "locations" .= locations ]

let report (r: AnalysisResult) =
    let rules: Encoding list =
        (Lint.rules
         |> List.map (fun rule ->
             let configuration: Encoding = jobj [ "enabled" .= (rule.Level <> LintLevel.Off); "level" .= level rule.Level ]
             jobj [ "id" .= rule.Id.Key; "helpUri" .= helpUri; "defaultConfiguration" .= configuration ]))
        @ ((queueRules @ cleanupRules) |> List.map (fun id -> jobj [ "id" .= id; "helpUri" .= helpUri ]))
    let results =
        (r.Lints |> List.map (fun l -> result l.Rule.Key (level l.Level) l.Message (location l.Path l.Line (Some l.Column) None)))
        @ [ for e in r.Queue do
                for v in e.Violations do
                    let lvl = if v.Band = Critical then "error" else "warning"
                    yield result v.Rule.Key lvl $"{e.Name}: {v.Rule.Key} is {Report.fmt v.Value}, limit {Report.fmt v.Limit}" (location e.Path e.Line None (Some e.EndLine)) ]
        @ (r.Cleanup.UnusedPrivate |> List.map (fun c -> result "unused-private" "note" ("Unused private method: " + c.Name) (location c.Path c.Line None None)))
        @ (r.Cleanup.UnusedPublic |> List.map (fun c -> result "unreferenced-public" "note" ("Unreferenced public method: " + c.Name) (location c.Path c.Line None None)))
    let driver: Encoding = jobj [ "name" .= "dotnet-metrics"; "informationUri" .= helpUri; "rules" .= rules ]
    let run: Encoding = jobj [ "tool" .= (jobj [ "driver" .= driver ]: Encoding); "results" .= results ]
    jobj [ "version" .= "2.1.0"
           "$schema" .= "https://docs.oasis-open.org/sarif/sarif/v2.1.0/errata01/os/schemas/sarif-schema-2.1.0.json"
           "runs" .= [ run ] ]
    : Encoding

let render r = (report r).ToString (JsonWriterOptions (Indented = true))

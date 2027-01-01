/// The report as one self-contained HTML page: the Markdown report's sections
/// as plain tables, styled and scripted inline, with the JSON report embedded.
/// Nothing is fetched. The script only sorts, filters, collapses and
/// downloads, so the page reads the same without it.
module DotnetMetrics.Html

open System.IO
open System.Net
open FSharpPlus

type Node =
    | Text of string
    | Raw of string
    | El of tag: string * attrs: (string * string) list * children: Node list
    | Many of Node list

let private esc (s: string) = WebUtility.HtmlEncode s

let rec markup =
    function
    | Text s -> esc s
    | Raw s -> s
    | Many ns -> ns |> List.map markup |> String.concat ""
    | El (tag, attrs, children) ->
        let a = attrs |> List.map (fun (k, v) -> if v = "" && k <> "value" then $" {k}" else $" {k}=\"{esc v}\"") |> String.concat ""
        if tag = "meta" || tag = "input" then $"<{tag}{a}>"
        else $"<{tag}{a}>" + (children |> List.map markup |> String.concat "") + $"</{tag}>"

let private el tag children = El (tag, [], children)
let private t s = Text s
let private para s = el "p" [ t s ]
let private none = Many []
let private codeOf s = el "code" [ t s ]
let private em s = el "p" [ el "em" [ t s ] ]

let private textCell s = el "td" [ t s ]

let private numCell (x: float option) =
    match x with
    | Some v -> El ("td", [ "data-value", string v ], [ t (Report.fmt v) ])
    | None -> textCell "-"

let private intCell (x: int) = numCell (Some (float x))

let private table attrs headers (rows: Node list list) =
    El ("div", [ "class", "scroll" ], [ El ("table", attrs, [ el "thead" [ el "tr" [ for h in headers -> el "th" [ t h ] ] ]; el "tbody" [ for r in rows -> el "tr" r ] ]) ])

let private sortable = [ "class", "sortable" ]

let private section id title (body: Node list) = El ("section", [ "id", id ], el "h2" [ t title ] :: body)

let private moreLine shown total =
    if total > shown then El ("p", [ "class", "note" ], [ t $"and {total - shown} more; use "; codeOf "--format json"; t " for all." ]) else none

/// A sortable table of the first top of xs, a row each, and how many more there are; "none" when xs is empty.
let private topTable top headers (xs: 'T list) row =
    if xs.IsEmpty then em "none" else Many [ table sortable headers (xs |> List.truncate top |> List.map row); moreLine top xs.Length ]

let private allTable headers xs row = topTable System.Int32.MaxValue headers xs row

/// The first Report.defaultTop of xs, an item each, and how many more there are.
let private cappedList (xs: 'T list) item =
    [ el "ul" (xs |> List.truncate Report.defaultTop |> List.map (item >> el "li")); moreLine Report.defaultTop xs.Length ]

// --- sections -------------------------------------------------------------

let private leftOutNote (lead: string, rules) =
    let parts = rules |> List.map (fun (rule, n) -> [ codeOf rule; t $" ({n})" ]) |> List.intercalate [ t " · " ]
    El ("p", [ "class", "note" ], t (lead + ": ") :: parts @ [ t "." ])

let private summarySection (r: AnalysisResult) =
    section "summary" "Summary"
        (table [] [ "Metric"; "Value" ] [ for l, v in Report.summaryRows r.Summary r.Queue -> [ textCell l; textCell v ] ]
         :: (Report.leftOutLines r.LeftOut |> List.map leftOutNote))

let private errorsSection (errors: FileError list) =
    if errors.IsEmpty then none
    else section "errors" "Files not analyzed" [ el "ul" [ for e in errors |> List.sortBy _.Path -> el "li" [ codeOf e.Path; t (": " + e.Error) ] ] ]

let private sinceBaselineSection (since: SinceBaseline option) =
    match since with
    | None -> none
    | Some s ->
        let row status (e: QueueEntry) before now =
            [ textCell status; el "td" [ codeOf e.Name ]; textCell $"{e.Path}:{e.Line}"; numCell before; numCell now ]
        let rows =
            (s.Fixed |> List.map (fun e -> row "fixed" e (Some e.Score) None))
            @ (s.Worse |> List.map (fun c -> row "worse" c.Entry (Some c.BeforeScore) (Some c.Entry.Score)))
            @ (s.Improved |> List.map (fun c -> row "improved" c.Entry (Some c.BeforeScore) (Some c.Entry.Score)))
            @ (s.New |> List.map (fun e -> row "new" e None (Some e.Score)))
            @ (s.NotAnalyzed |> List.map (fun e -> row "not analyzed" e (Some e.Score) None))
        section "since-baseline" "Since the baseline"
            [ para (Report.baselineCounts s)
              (if rows.IsEmpty then none else table sortable [ "Status"; "Name"; "Where"; "Score before"; "Score now" ] rows) ]

let private functionFigures (e: QueueEntry) =
    let figure (text, broken) = if broken then el "strong" [ t text ] else t text
    Many ((Report.functionFigures e |> List.map figure |> List.intersperse (t ", ")) @ [ t (Report.reachFigure e) ])

let private queueItem (e: QueueEntry) =
    let severity = Rules.bandName e.Severity
    let fileFigure v = el "strong" [ t ((Report.fileFigure v).Trim '*') ]
    let figures =
        if e.Kind = QueueKind.File then Many (e.Violations |> List.map fileFigure |> List.intersperse (t ", ")) else functionFigures e
    El ("li", [ "data-severity", severity ],
        [ El ("span", [ "class", "badge " + severity ], [ t severity ])
          t " "
          codeOf e.Name
          t (Report.location e)
          t ": "
          figures
          t (Report.changesNote e)
          t ". "
          El ("span", [ "class", "actions" ], [ t (String.concat " " e.Actions) ]) ])

let private queueSection (entries: QueueEntry list) top =
    section "queue" "Refactoring queue"
        (if entries.IsEmpty then [ em "nothing over the thresholds" ]
         else
             [ El ("div", [ "class", "controls needs-js" ],
                   t "Show:" :: [ for sev in [ "critical"; "warning" ] ->
                                     el "label" [ El ("input", [ "type", "checkbox"; "class", "severity-filter"; "value", sev; "checked", "" ], []); t (" " + sev) ] ])
               El ("ol", [ "class", "queue" ], entries |> List.truncate top |> List.map queueItem)
               moreLine top entries.Length ])

let private hotspotsSection (r: AnalysisResult) =
    match r.Churn with
    | None -> none
    | Some churn ->
        section "hotspots" "Hotspots"
            [ para (Report.hotspotsIntro r.Thresholds churn.Days)
              allTable [ "File"; "Changes"; "Cyclomatic"; "Risk" ] r.Hotspots (fun h ->
                  [ textCell h.Path; intCell h.Changes; intCell h.Complexity; numCell (Some h.Risk) ]) ]

let private unusualSection (r: AnalysisResult) =
    match r.UnusualChanges with
    | None -> none
    | Some { Examined = commits; Unusual = changes } ->
        section "unusual" "Unusual changes"
            [ para (Report.unusualIntro r.Thresholds commits)
              allTable [ "Commit"; "Date"; "Entropy change"; "z"; "Files"; "Subject" ] changes (fun { Commit = c; Z = z } ->
                  [ el "td" [ codeOf (c.Sha.Substring (0, min 8 c.Sha.Length)) ]
                    textCell c.Date
                    El ("td", [ "data-value", string c.Delta ], [ t (Report.signed c.Delta) ])
                    numCell (Some z)
                    intCell c.Files.Length
                    textCell c.Subject ]) ]

let private unusualFilesSection (r: AnalysisResult) =
    section "unusual-files" "Unusual files"
        [ para (Report.unusualFilesIntro r.Thresholds r.IncludeTests)
          allTable [ "File"; "Surprisal (bits a word)"; "z"; "Words" ] r.UnusualFiles (fun f ->
              [ textCell (f.Path + if f.Test then Report.testMark else "")
                numCell (Some f.Surprisal); numCell (Some f.Z); intCell f.Words ]) ]

/// Where p is, marked when isTest says it is test code.
let private placeText isTest (p: Place) = t ($" ({p.Path}:{p.Line}-{p.EndLine})" + if isTest p then Report.testMark else "")

let private placeCell isTest (p: Place) = el "td" [ codeOf p.Name; placeText isTest p ]

let private duplicatesSection (r: AnalysisResult) top =
    let placeCell = placeCell (Report.isTestPlace r)
    let ordered = Report.ordered r.Thresholds
    section "duplicates" "Near-duplicates"
        [ para (Report.duplicatesIntro r.Thresholds r.IncludeTests)
          topTable top ([ "Distance" ] @ (if ordered then [ "Ordered" ] else []) @ [ "Definition"; "Near-copy" ]) r.Duplicates (fun d ->
              [ El ("td", [ "data-value", string d.Distance ], [ t (Report.fixed2 d.Distance) ])
                if ordered then textCell (Report.orderedScore d)
                placeCell d.A
                placeCell d.B ]) ]

let private patternsSection id title intro (r: AnalysisResult) top (found: Abstraction list option) =
    let isTest = Report.isTestPlace r
    section id title
        [ para intro
          (match found with
           | None -> el "p" [ t "Not looked for ("; codeOf Abstractions.SkipFlag; t ")." ]
           | Some found ->
               topTable top [ "Saves"; "Uses"; "Params"; "Pattern"; "Where" ] found (fun a ->
                   [ intCell a.Saving; intCell a.Uses; intCell a.Arity; el "td" [ codeOf a.Pattern ]
                     textCell (Report.sitesText isTest a.Sites) ])) ]

let private abstractionsSection (r: AnalysisResult) top =
    patternsSection "abstractions" "Abstraction opportunities" (Report.abstractionsIntro r.Thresholds r.IncludeTests) r top r.Abstractions

let private sharedRunsSection (r: AnalysisResult) top =
    patternsSection "shared-runs" "Shared statement runs" (Report.sharedRunsIntro r.Thresholds) r top r.SharedRuns

let private repeatedSection (r: AnalysisResult) top =
    let sites = Report.sitesText (Report.isTestPlace r)
    section "repeated-bodies" "Repeated bodies"
        [ para (Report.repeatedIntro r.Thresholds r.IncludeTests)
          topTable top [ "Match"; "Language"; "Tokens"; "Copies"; "Definitions" ] r.RepeatedBodies (fun g ->
              [ textCell (Report.bodyMatch g); textCell (Report.languageName g.Language); intCell g.TokenCount; intCell g.Definitions.Length
                textCell (sites g.Definitions) ]) ]

let private parameterizedSection (r: AnalysisResult) top =
    let sites = Report.sitesText (Report.isTestPlace r)
    section "parameterized-bodies" "Parameterized bodies"
        [ para (Report.parameterizedIntro r.Thresholds r.IncludeTests)
          topTable top [ "Varies"; "Tokens"; "Copies"; "Definitions" ] r.ParameterizedBodies (fun g ->
              [ textCell (Report.variations g); intCell g.TokenCount; intCell g.Instances.Length
                textCell (sites (g.Instances |> List.map _.Definition)) ]) ]

let private clonesSection (r: AnalysisResult) top =
    let isTest = Report.isTestPlace r
    let members (f: CloneFamily) =
        let shown = f.Members |> List.truncate Report.familyMembersShown
        el "td"
            [ el "ul"
                  [ for m in shown do
                        yield el "li" [ codeOf m.Definition.Name; placeText isTest m.Definition; t $": {Report.memberShare m}" ]
                    if f.Members.Length > shown.Length then
                        yield el "li" [ t $"and {f.Members.Length - shown.Length} more" ] ] ]
    section "clones" "Cloned code"
        [ para (Report.clonesIntro r.Thresholds r.IncludeTests)
          topTable top [ "Copied lines"; "Definitions"; "Pairs"; "Definitions and the lines they share" ] r.CloneFamilies (fun f ->
              [ intCell f.CopiedLines; intCell f.Members.Length; intCell f.Pairs; members f ]) ]

let private testsSection (r: AnalysisResult) top =
    let tests = r.Tests
    let testCell (c: TestCase) = el "td" [ codeOf c.Id; t $" ({c.Place.Path}:{c.Place.Line})" ]
    section "tests" "Tests"
        (if tests.Cases.IsEmpty then [ em Report.noTests ]
         else
             [ para (Report.testsOverview tests)
               el "h3" [ t "Similar tests" ]
               para (Report.similarTestsIntro r.Thresholds)
               topTable top [ "Similarity"; "Test"; "Similar test" ] tests.Similar (fun s ->
                   [ El ("td", [ "data-value", string s.Similarity ], [ t (Report.fixed2 s.Similarity) ]); testCell s.A; testCell s.B ])
               el "h3" [ t "Not reached by tests" ]
               (if tests.Unreached.IsEmpty then em "none"
                else
                    Many (para Report.unreachedIntro
                          :: cappedList tests.Unreached (fun p -> [ codeOf p.Name; t $" ({p.Path}:{p.Line}-{p.EndLine})" ]))) ])

let private cleanupSection (c: CleanupCandidates) =
    let part title (entries: CleanupEntry list) =
        if entries.IsEmpty then none
        else
            Many (el "h3" [ t title ] :: cappedList entries (fun e -> [ codeOf e.Name; t $" ({e.Path}:{e.Line})" ]))
    section "cleanup" "Cleanup candidates"
        (if c.UnusedPrivate.IsEmpty && c.UnusedPublic.IsEmpty then [ em "none" ]
         else
             [ para "No mention of these was found in the analyzed files. Reflection, serializers and outside callers can't be seen, so check public methods before removing them."
               part "Unused private methods" c.UnusedPrivate
               part "Unreferenced public methods" c.UnusedPublic ])

let private lintsSection (lints: LintFinding list) =
    section "lints" "Lint findings"
        (if lints.IsEmpty then [ em "none" ]
         else
             para Report.lintsIntro
             :: cappedList lints (fun l -> [ codeOf $"{l.Path}:{l.Line}"; t $" {l.Level.Key} "; codeOf l.Rule.Key; t (": " + l.Message) ]))

let private filesSection (files: FileMetrics list) =
    section "files" "Files"
        [ El ("div", [ "class", "controls needs-js" ], [ El ("input", [ "type", "search"; "id", "files-filter"; "placeholder", "Filter by path"; "aria-label", "Filter files by path" ], []) ])
          table [ "class", "sortable"; "id", "files-table" ] [ "File"; "LOC"; "SLOC"; "Cyclomatic"; "Cognitive"; "Halstead V"; "Maintainability"; "Instability" ]
              [ for f in files |> List.sortBy _.Path ->
                    [ textCell f.Path
                      intCell f.Loc.Loc
                      intCell f.Loc.Sloc
                      intCell f.Cyclomatic
                      intCell f.Cognitive
                      numCell (Some f.Halstead.Volume)
                      numCell (f.Maintainability |> Option.map _.WithoutComments)
                      numCell f.Context.Coupling.Instability ] ] ]

let private architectureSection (files: FileMetrics list) (edges: (string * string) list) =
    section "architecture" "Architecture"
        [ el "h3" [ t "Coupling" ]
          table sortable [ "File"; "Efferent (Ce)"; "Afferent (Ca)"; "Instability"; "Band" ]
              [ for f in files |> List.sortBy _.Path -> [ textCell f.Path; intCell f.Context.Coupling.Efferent; intCell f.Context.Coupling.Afferent; numCell f.Context.Coupling.Instability; textCell f.Context.Coupling.Band.Label ] ]
          el "h3" [ t "Dependencies" ]
          (if edges.IsEmpty then em "no internal dependencies"
           else el "ul" [ for a, b in List.sort edges -> el "li" [ codeOf a; t " -> "; codeOf b ] ]) ]

let private thresholdsSection (r: AnalysisResult) =
    section "thresholds" "Thresholds"
        [ table [] [ "Rule"; "Warning"; "Critical" ] [ for l, w, c in Report.thresholdRows r.Thresholds -> [ textCell l; textCell w; textCell c ] ] ]

// --- the page -------------------------------------------------------------

let private asset name =
    let assembly = System.Reflection.Assembly.GetExecutingAssembly ()
    use stream = assembly.GetManifestResourceStream ("DotnetMetrics.Resources." + name)
    if isNull stream then failwith $"missing resource: {name}"
    use reader = new StreamReader (stream)
    reader.ReadToEnd ()

let render (r: AnalysisResult) top =
    let json = (Json.render r).Replace ("<", "\\u003c")
    let head =
        el "head"
            [ El ("meta", [ "charset", "utf-8" ], [])
              El ("meta", [ "name", "viewport"; "content", "width=device-width, initial-scale=1" ], [])
              el "title" [ t "Code Metrics Report" ]
              el "style" [ Raw (asset "report.css") ] ]
    let body =
        el "body"
            [ el "main"
                  [ el "header"
                        [ el "h1" [ t "Code Metrics Report" ]
                          El ("div", [ "class", "toolbar needs-js" ],
                              [ El ("button", [ "type", "button"; "id", "theme-toggle"; "title", "Colour theme: follows the system until you pick one" ], [ t "Theme: auto" ])
                                El ("button", [ "type", "button"; "id", "download-json" ], [ t "Download JSON" ]) ]) ]
                    summarySection r
                    errorsSection r.Errors
                    sinceBaselineSection r.SinceBaseline
                    queueSection r.Queue top
                    hotspotsSection r
                    unusualSection r
                    unusualFilesSection r
                    duplicatesSection r top
                    clonesSection r top
                    repeatedSection r top
                    parameterizedSection r top
                    abstractionsSection r top
                    sharedRunsSection r top
                    testsSection r top
                    cleanupSection r.Cleanup
                    lintsSection r.Lints
                    filesSection r.Files
                    architectureSection r.Files r.Edges
                    thresholdsSection r ]
              El ("script", [ "type", "application/json"; "id", "metrics-data" ], [ Raw json ])
              el "script" [ Raw (asset "report.js") ] ]
    "<!doctype html>\n" + markup (El ("html", [ "lang", "en" ], [ head; body ])) + "\n"

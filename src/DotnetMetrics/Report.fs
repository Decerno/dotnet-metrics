/// The Markdown report: first what to fix, then the numbers behind it.
module DotnetMetrics.Report

open System
open System.Globalization
open System.Text.RegularExpressions

let defaultTop = 25

/// A number for display: whole when exact, one decimal otherwise.
let fmt (x: float) =
    if x = Math.Round x && abs x < 1e15 then string (int64 x)
    else x.ToString ("0.0", CultureInfo.InvariantCulture)

let fmtOpt = Option.map fmt >> Option.defaultValue "-"

let fixed2 (x: float) = x.ToString ("0.00", CultureInfo.InvariantCulture)

/// Inline code fenced by one more backtick than its longest run of them.
let code (s: string) =
    let longest = Regex.Matches (s, "`+") |> Seq.map _.Length |> Seq.fold max 0
    let fence = String ('`', longest + 1)
    let pad = if s.StartsWith "`" || s.EndsWith "`" then " " else ""
    fence + pad + s + pad + fence

let cell (s: string) = s.Replace ("|", "\\|")

let plural n (noun: string) = $"{n} {noun}" + (if n = 1 then "" else "s")

let private lines (xs: string seq) = String.concat "" xs

// --- the queue ------------------------------------------------------------

let private metricLabels: (string * (string -> string)) list =
    [ "cyclomatic", sprintf "CC %s"
      "cognitive", sprintf "cognitive %s"
      "nesting", sprintf "nesting %s"
      "lines", (fun v -> v + (if v = "1" then " line" else " lines"))
      "params", (fun v -> v + (if v = "1" then " param" else " params"))
      "maintainability", sprintf "MI %s" ]

let reachFigure (e: QueueEntry) =
    match Queue.metric "reach" e with
    | Some r when r > 0.0 -> $", reach {fmt r}"
    | _ -> ""

let private functionFigures (e: QueueEntry) =
    let broken = e.Violations |> List.map _.Rule |> Set.ofList
    let parts =
        metricLabels
        |> List.map (fun (k, label) ->
            let text = label (Queue.metric k e |> fmtOpt)
            if broken.Contains k then $"**{text}**" else text)
    String.concat ", " parts + reachFigure e

let fileFigure (v: Violation) =
    match v.Rule with
    | "hotspot" -> $"**risk {fmt v.Value}**"
    | "file-lines" -> $"**{fmt v.Value} source lines**"
    | _ -> $"**{fmt v.Value} dependencies**"

let private location (e: QueueEntry) = if e.Kind = "file" then "" else $" ({e.Path}:{e.Line}-{e.EndLine})"

let private changesNote (e: QueueEntry) =
    match e.Changes with
    | Some c when c > 0 -> ", " + plural c "change"
    | _ -> ""

let private queueLine i (e: QueueEntry) =
    let figures = if e.Kind = "file" then e.Violations |> List.map fileFigure |> String.concat ", " else functionFigures e
    let actions = String.concat " " e.Actions
    $"{i + 1}. **{Rules.bandName e.Severity}** {code e.Name}{location e}: {figures}{changesNote e}. {actions}\n"

let renderQueue (entries: QueueEntry list) top =
    "## Refactoring queue\n\n"
    + if entries.IsEmpty then "_nothing over the thresholds_\n"
      else
          (entries |> List.truncate top |> List.mapi queueLine |> lines)
          + if entries.Length > top then $"\nand {entries.Length - top} more; use `--format json` for all.\n" else ""

// --- since the baseline -------------------------------------------------

let private scoreMove (c: Change) =
    let changed =
        if c.Changed.IsEmpty then ""
        else " (" + (c.Changed |> List.sortBy fst |> List.map (fun (k, (a, b)) -> $"{k} {fmt a} → {fmt b}") |> String.concat ", ") + ")"
    $"- {code c.Entry.Name}{location c.Entry}: score {fmt c.BeforeScore} → {fmt c.Entry.Score}{changed}\n"

let private namedEntry (e: QueueEntry) = $"- {code e.Name}{location e}\n"

let private baselineGroup title (ls: string list) top =
    if ls.IsEmpty then ""
    else
        $"\n### {title}\n\n" + lines (List.truncate top ls)
        + if ls.Length > top then $"- and {ls.Length - top} more\n" else ""

let renderSinceBaseline (since: SinceBaseline option) top =
    match since with
    | None -> ""
    | Some s ->
        let notAnalyzed =
            if s.NotAnalyzed.IsEmpty then "" else $" {s.NotAnalyzed.Length} in files not analyzed this time, so not judged."
        "## Since the baseline\n\n"
        + $"{s.Fixed.Length} fixed, {s.Improved.Length} improved, {s.Worse.Length} worse, {s.New.Length} new, {s.Unchanged} unchanged.{notAnalyzed}\n"
        + baselineGroup "Fixed" (s.Fixed |> List.map namedEntry) top
        + baselineGroup "Worse" (s.Worse |> List.map scoreMove) top
        + baselineGroup "Improved" (s.Improved |> List.map scoreMove) top
        + baselineGroup "New" (s.New |> List.map namedEntry) top
        + baselineGroup "In files not analyzed" (s.NotAnalyzed |> List.map namedEntry) top
        + "\n"

// --- hotspots and information -------------------------------------------

let hotspotsIntro (limits: Limits) days =
    let minChanges = fmt (Thresholds.get limits "hotspot" "min-changes")
    $"Complex files that changed at least {minChanges} times in the last {days} days."

let renderHotspots (r: AnalysisResult) =
    match r.Changes with
    | None -> ""
    | Some _ ->
        "## Hotspots\n\n" + hotspotsIntro r.Thresholds (defaultArg r.Days 0) + "\n\n"
        + (if r.Hotspots.IsEmpty then "_none_\n"
           else
               "| File | Changes | Cyclomatic | Risk |\n|---|---|---|---|\n"
               + (r.Hotspots |> List.map (fun h -> $"| {cell h.Path} | {h.Changes} | {h.Complexity} | {fmt h.Risk} |\n") |> lines))
        + "\n"

let signed x = (if x > 0.0 then "+" else "") + fmt x

let unusualIntro (limits: Limits) =
    "Commits whose change to the code's information content, the entropy of its words in bits, was more than "
    + fmt (Thresholds.get limits "unusual" "z")
    + " standard deviations from the commits before them. Usually a feature landing, a removal or imported code: worth a closer review."

let renderUnusual (r: AnalysisResult) =
    match r.UnusualChanges with
    | None -> ""
    | Some (commits, changes) ->
        "## Unusual changes\n\n" + unusualIntro r.Thresholds + " Of the last " + plural commits "commit" + $" that changed analyzed code, tests aside.\n\n"
        + (if changes.IsEmpty then "_none_\n"
           else
               "| Commit | Date | Entropy change | z | Files | Subject |\n|---|---|---|---|---|---|\n"
               + (changes
                  |> List.map (fun c -> $"| {c.Sha.Substring (0, min 8 c.Sha.Length)} | {c.Date} | {signed c.Delta} | {fmtOpt c.Z} | {c.Files.Length} | {cell c.Subject} |\n")
                  |> lines))
        + "\n"

/// What marks test code among findings.
let testMark = " (test)"

let unusualFilesIntro (limits: Limits) inTests =
    "Files whose words are unusually surprising for this project: the bits each word takes, on average, given the words of the other files, more than "
    + fmt (Thresholds.get limits "unusual" "z")
    + " standard deviations above the files' mean. Often vendored, generated or example code, or a concern that belongs elsewhere. "
    + (if inTests then "Test files are scored against test files, marked (test); " else "Tests aside, and ")
    + $"files under {Entropy.minWords} words aside."

let renderUnusualFiles (r: AnalysisResult) =
    "## Unusual files\n\n" + unusualFilesIntro r.Thresholds r.IncludeTests + "\n\n"
    + (if r.UnusualFiles.IsEmpty then "_none_\n"
       else
           "| File | Surprisal (bits a word) | z | Words |\n|---|---|---|---|\n"
           + (r.UnusualFiles
              |> List.map (fun f ->
                  let path = f.Path + if f.Test then testMark else ""
                  $"| {cell path} | {fmt f.Surprisal} | {fmt f.Z} | {f.Words} |\n")
              |> lines))
    + "\n"

/// What copy detection leaves out: test code unless inTests, and definitions under the given size.
let private copiesScope inTests under =
    if inTests then $"Test code included, marked (test); definitions under {under} aside."
    else $"Tests aside, and definitions under {under}."

let duplicatesIntro (limits: Limits) inTests =
    let d = Thresholds.get limits "duplicates"
    let maxD, minT, minF = d "max-distance", d "min-tokens", d "min-tokens-fsharp"
    let maxDText = maxD.ToString CultureInfo.InvariantCulture
    "Pairs of definitions that are near-copies: once locals are renamed and strings blanked, compressing the two together takes little more than compressing either alone. "
    + $"The distance is their normalized compression distance, 0 for the same code; pairs at or under {maxDText} are listed, closest first. "
    + (match d "min-token-overlap", d "min-ordered-overlap" with
       | 0.0, _ -> ""
       | overlap, 0.0 -> $"Pairs sharing {fmt (overlap * 100.0)}%% of the longer one's tokens, in any order, are compared too. "
       | overlap, ordered ->
           $"Pairs sharing {fmt (overlap * 100.0)}%% of the longer one's tokens, in any order, are compared too, "
           + $"and listed whatever their distance when {fmt (ordered * 100.0)}%% of them are in the same order; the Ordered column gives that share. ")
    + "Extract what they share, or keep one. " + copiesScope inTests $"{fmt minT} tokens ({fmt minF} in F#)"

let place (p: Place) = $"{code p.Name} ({p.Path}:{p.Line}-{p.EndLine})"

/// Is p a test definition among r's files?
let isTestPlace (r: AnalysisResult) =
    let tests =
        set [ for f in r.Files do
                  for fn in f.Functions do
                      if fn.Kind = "test" then yield f.Path, fn.Line, fn.Column ]
    fun (p: Place) -> tests.Contains (p.Path, p.Line, p.Column)

let private markedPlace isTest (p: Place) = place p + (if isTest p then testMark else "")

/// The share of tokens an ordered check found in order, or nothing.
let orderedScore (d: Duplicate) =
    d.OrderedOverlap |> Option.map (fun x -> fmt (100.0 * x) + "%") |> Option.defaultValue ""

/// Whether near-duplicates show the Ordered column.
let ordered (limits: Limits) = Thresholds.get limits "duplicates" "min-ordered-overlap" > 0.0

let renderDuplicates (r: AnalysisResult) top =
    let ordered = ordered r.Thresholds
    "## Near-duplicates\n\n" + duplicatesIntro r.Thresholds r.IncludeTests + "\n\n"
    + (if r.Duplicates.IsEmpty then "_none_\n"
       else
           (if ordered then "| Distance | Ordered | Definition | Near-copy |\n|---|---|---|---|\n" else "| Distance | Definition | Near-copy |\n|---|---|---|\n")
           + (let place = markedPlace (isTestPlace r)
              let score d = if ordered then $" {orderedScore d} |" else ""
              r.Duplicates |> List.truncate top |> List.map (fun d -> $"| {fixed2 d.Distance} |{score d} {cell (place d.A)} | {cell (place d.B)} |\n") |> lines)
           + if r.Duplicates.Length > top then $"\n{r.Duplicates.Length - top} more in the JSON output.\n" else "")
    + "\n"

let abstractionsIntro (limits: Limits) inTests =
    let a = Thresholds.get limits "abstractions"
    let minSize, maxArity, minUses = a "min-size", a "max-arity", a "min-uses"
    "Code shapes that recur often enough for one method to replace them. "
    + "Each pattern is the most specific code its uses share, with ?a, ?b and so on where they differ; "
    + "a local the pattern declares stays a local of the new method, not a parameter. "
    + "Saves is roughly how many bits extracting it removes, each syntax node weighed by how unlikely the code's own grammar finds it where it stands: every use becomes a call, less the new method. "
    + (if inTests then "Test code included, marked (test); " else "Tests aside; ")
    + $"patterns of at least {fmt minSize} nodes with at most {fmt maxArity} parameters, used at least {fmt minUses} times."

let sharedRunsIntro (limits: Limits) =
    let a = Thresholds.get limits "abstractions"
    let runs = Thresholds.get limits "shared-runs"
    let minSize, maxArity = a "min-size", a "max-arity"
    let minMatched, density = runs "min-matched", runs "min-match-density"
    let inARow = plural (int (runs "max-gap")) "statement"
    "Statements from clones, near-duplicates and repeated bodies that could form a shared method. Patterns and savings use the same scoring as abstraction opportunities. "
    + "A run takes in a declaration only when no code after it uses the local. "
    + $"A run may step over up to {inARow} in a row that touch no local it reads or writes, to be moved out of its way: "
    + $"Gaps counts them, each costs its use a node's bits, and the pattern leaves them out; a run that steps over any matches at least {fmt minMatched} statements and {fmt (density * 100.0)}%% of its span. "
    + $"Runs of at least two statements and {fmt minSize} nodes with at most {fmt maxArity} parameters."

let sitesShown = 3

/// The first definitions an abstraction is used in, then how many more.
let sitesText isTest (sites: Place list) =
    let shown = sites |> List.truncate sitesShown |> List.map (fun p -> $"{p.Name} ({p.Path}:{p.Line})" + if isTest p then testMark else "")
    String.concat ", " shown + if sites.Length > sitesShown then $" and {sites.Length - sitesShown} more" else ""

let private patternTable isRun (r: AnalysisResult) top (found: Abstraction list option) =
    (match found with
       | None -> $"Not looked for (`{Abstractions.SkipFlag}`).\n"
       | Some [] -> "_none_\n"
       | Some found ->
           let isTest = isTestPlace r
           (if isRun then "| Saves | Uses | Params | Gaps | Pattern | Where |\n|---|---|---|---|---|---|\n"
            else "| Saves | Uses | Params | Pattern | Where |\n|---|---|---|---|---|\n")
           + (found
              |> List.truncate top
              |> List.map (fun a ->
                  let gaps = if isRun then $" {a.Gaps} |" else ""
                  $"| {a.Saving} | {a.Uses} | {a.Arity} |{gaps} {cell (code a.Pattern)} | {cell (sitesText isTest a.Sites)} |\n")
              |> lines)
           + if found.Length > top then $"\n{found.Length - top} more in the JSON output.\n" else "")
    + "\n"

let renderAbstractions (r: AnalysisResult) top =
    "## Abstraction opportunities\n\n" + abstractionsIntro r.Thresholds r.IncludeTests + "\n\n" + patternTable false r top r.Abstractions

let renderSharedRuns (r: AnalysisResult) top =
    "## Shared statement runs\n\n" + sharedRunsIntro r.Thresholds + "\n\n" + patternTable true r top r.SharedRuns

let repeatedIntro (limits: Limits) inTests =
    let minTokens = Thresholds.get limits "repeated-bodies" "min-tokens"
    "Exact groups match after renaming locals and blanking strings; two methods returning different strings can match. "
    + "Qualifiers-differ groups also match a field with and without this or Me. "
    + "Field-renamed groups also number fields declared on the containing type. "
    + "Bodies that only read, write or return one name are left out, and so are groups whose copies all belong to one parameterized group, which lists them. "
    + "Groups can overlap. Most tokens repeated first. "
    + (if minTokens > 1.0 then copiesScope inTests $"{fmt minTokens} body tokens"
       elif inTests then "Test code included, marked (test); empty bodies aside."
       else "Tests aside, and empty bodies.")

/// A language as its users write it.
let languageName =
    function
    | "csharp" -> "C#"
    | "fsharp" -> "F#"
    | "vb" -> "VB"
    | id -> id

let bodyMatch (g: RepeatedBody) =
    match g.Match with
    | Exact -> "Exact"
    | QualifiersDiffer -> "Qualifiers differ"
    | FieldsRenamed -> "Fields renamed"

let bodyMatchKey =
    function
    | Exact -> "exact"
    | QualifiersDiffer -> "qualifiers_differ"
    | FieldsRenamed -> "fields_renamed"

let renderRepeatedBodies (r: AnalysisResult) top =
    let sites = sitesText (isTestPlace r)
    "## Repeated bodies\n\n" + repeatedIntro r.Thresholds r.IncludeTests + "\n\n"
    + (if r.RepeatedBodies.IsEmpty then "_none_\n"
       else
           "| Match | Language | Tokens | Copies | Definitions |\n|---|---|---|---|---|\n"
           + (r.RepeatedBodies |> List.truncate top |> List.map (fun g ->
                $"| {bodyMatch g} | {languageName g.Language} | {g.TokenCount} | {g.Definitions.Length} | {cell (sites g.Definitions)} |\n") |> lines)
           + if r.RepeatedBodies.Length > top then $"\n{r.RepeatedBodies.Length - top} more in the JSON output.\n" else "")
    + "\n"

let parameterizedIntro (limits: Limits) inTests =
    let minTokens = Thresholds.get limits "parameterized-bodies" "min-tokens"
    "Whole bodies alike once calls (@) and type names (^) are numbered too, as fields (#) are, each name keeping its slot wherever it recurs. "
    + "Alike structure can hide different operations: read the calls before sharing code. Most tokens repeated first. "
    + copiesScope inTests $"{fmt minTokens} body tokens"

/// The slots whose names differ between instances, with the names each takes.
let variations (g: ParameterizedBody) =
    let slots prefix select =
        g.Instances
        |> List.map select
        |> List.transpose
        |> List.mapi (fun i names -> i, List.distinctBy (Syntax.nameKey g.Language) names)
        |> List.choose (fun (i, names) ->
            if names.Length < 2 then None
            else
                let shown = names |> List.truncate sitesShown |> String.concat ", "
                let more = if names.Length > sitesShown then $" and {names.Length - sitesShown} more" else ""
                Some $"{prefix}{i} = {shown}{more}")
    [ if g.Varies.HasFlag Varying.Calls then yield! slots "@" _.Calls
      if g.Varies.HasFlag Varying.Types then yield! slots "^" _.Types
      if g.Varies.HasFlag Varying.Fields then yield! slots "#" _.Fields ]
    |> String.concat " / "

/// The kinds of slot a group varies in, as JSON names them.
let varyingKeys (v: Varying) =
    [ if v.HasFlag Varying.Calls then "calls"
      if v.HasFlag Varying.Types then "types"
      if v.HasFlag Varying.Fields then "fields" ]

let renderParameterizedBodies (r: AnalysisResult) top =
    let sites = sitesText (isTestPlace r)
    "## Parameterized bodies\n\n" + parameterizedIntro r.Thresholds r.IncludeTests + "\n\n"
    + (if r.ParameterizedBodies.IsEmpty then "_none_\n"
       else
           "| Varies | Tokens | Copies | Definitions |\n|---|---|---|---|\n"
           + (r.ParameterizedBodies |> List.truncate top |> List.map (fun g ->
                $"| {cell (variations g)} | {g.TokenCount} | {g.Instances.Length} | {cell (sites (g.Instances |> List.map _.Definition))} |\n") |> lines)
           + if r.ParameterizedBodies.Length > top then $"\n{r.ParameterizedBodies.Length - top} more in the JSON output.\n" else "")
    + "\n"

let propertyIntro (limits: Limits) =
    let minMembers = Thresholds.get limits "property-runs" "min-members"
    let gapText = plural (int (Thresholds.get limits "property-runs" "max-gap")) "other statement"
    $"Statements of one block that copy at least {fmt minMembers} distinct members to the same-named members of another receiver, one run a row, "
    + $"with at most {gapText} between two members and none that jumps or may change either receiver. Gaps counts those statements. Most members, then fewest gaps, first."

/// A receiver as the place's language writes the current instance.
let receiverText (p: Place) (r: Receiver) =
    match r with
    | Self -> if (Language.ofPath p.Path |> Option.map _.Id) = Some "vb" then "Me" else "this"
    | Named name -> name
    | Created (typeName, _, _) -> "new " + typeName

/// Where a run is: its definition and the lines it spans.
let propertyLocation isTest (p: Place) (run: PropertyRun) =
    $"{p.Name} ({p.Path}:{run.FromLine}-{run.ToLine})" + if isTest p then testMark else ""

let renderPropertyRuns (r: AnalysisResult) top =
    let location = propertyLocation (isTestPlace r)
    "## Property copy runs\n\n" + propertyIntro r.Thresholds + "\n\n"
    + (if r.PropertyRuns.IsEmpty then "_none_\n"
       else
           "| Copies | Gaps | Source | Target | Members | Where |\n|---|---|---|---|---|---|\n"
           + (r.PropertyRuns |> List.truncate top |> List.map (fun (p, run) ->
                let members = String.concat ", " run.Members
                $"| {run.Members.Length} | {run.Gaps} | {cell (receiverText p run.Source)} | {cell (receiverText p run.Target)} | {cell members} | {cell (location p run)} |\n") |> lines)
           + if r.PropertyRuns.Length > top then $"\n{r.PropertyRuns.Length - top} more in the JSON output.\n" else "")
    + "\n"

let private windows n = plural n "window"

let clonesIntro (limits: Limits) inTests =
    let c = Thresholds.get limits "clones"
    let density = fmt (c "min-density" * 100.0)
    let vb, fs = fmt (c "min-shared-windows-vb"), fmt (c "min-shared-windows-fsharp")
    let shared = windows (int (c "min-shared-windows")) + $" ({vb} in VB, {fs} in F#)"
    let size = int (c "window-tokens")
    let bits = fmt (c "min-entropy")
    $"Copied code, in families. Each run of {size} body tokens, locals numbered within it and strings blanked, is a window; "
    + $"a definition is a clone when at least {density}%% of its windows are found in another definition of the same language, "
    + $"not counting windows of structure alone (brackets, else, return $0 ;), with partners sharing at least {shared}; "
    + $"partners whose shared tokens carry under {bits} bits a token, repetitive code such as a run of closing brackets, are left out. "
    + $"Clones that copy the same code form a family: two partner pairs meeting at a definition join when what each shares with it has that many windows in common, and at least {fmt (Clones.familyOverlap * 100.0)}%% of the larger pair's, "
    + "so a definition holding two different copied blocks can be in two families. "
    + "Largest first, by the lines its definitions share, summed. Extract the shared lines, or keep one copy. "
    + copiesScope inTests $"{size + Clones.minWindows - 1} body tokens"

let lineRanges (ranges: LineRange list) =
    ranges |> List.map (fun r -> if r.FromLine = r.ToLine then string r.FromLine else $"{r.FromLine}-{r.ToLine}") |> String.concat ", "

let familyMembersShown = 5

/// The lines a family member shares with the others.
let memberShare (m: CloneMember) = "lines " + lineRanges m.Lines

let renderClones (r: AnalysisResult) top =
    let place = markedPlace (isTestPlace r)
    let members (f: CloneFamily) =
        let shown = f.Members |> List.truncate familyMembersShown |> List.map (fun m -> place m.Definition + ": " + memberShare m)
        let more = f.Members.Length - shown.Length
        String.concat "<br>" (shown @ (if more > 0 then [ $"and {more} more" ] else []))
    let families = r.CloneFamilies
    "## Cloned code\n\n" + clonesIntro r.Thresholds r.IncludeTests + "\n\n"
    + (if families.IsEmpty then "_none_\n"
       else
           let count = if families.Length = 1 then "1 family" else $"{families.Length} families"
           let clones = plural r.Clones.Length "cloned definition"
           $"{count} among {clones} and their partners.\n\n"
           + "| Copied lines | Definitions | Pairs | Definitions and the lines they share |\n|---|---|---|---|\n"
           + (families
              |> List.truncate top
              |> List.map (fun f -> $"| {f.CopiedLines} | {f.Members.Length} | {f.Pairs} | {cell (members f)} |\n")
              |> lines)
           + if families.Length > top then $"\n{families.Length - top} more in the JSON output.\n" else "")
    + "\n"

// --- tests ----------------------------------------------------------------

let noTests = "no tests found: a test is a method a test attribute marks, such as [Fact], [Test] or [TestMethod]"

/// One line on the inventory: how many tests, of which frameworks, and how many lack an assertion.
let testsOverview (tests: TestInventory) =
    let cs = tests.Cases
    let frameworks =
        cs
        |> List.countBy (fun c -> defaultArg c.Framework "unknown")
        |> List.sortBy (fun (f, n) -> -n, f)
        |> List.map (fun (f, n) -> $"{f} {n}")
        |> String.concat ", "
    let parameterized = cs |> List.filter _.Parameterized |> List.length
    let bare = cs |> List.filter (_.Assertions >> List.isEmpty) |> List.length
    let skipped = cs |> List.filter _.Skip.IsSome |> List.length
    let count = plural cs.Length "test"
    let history =
        if tests.Runs = 0 then ""
        else
            let failing = cs |> List.filter (fun c -> c.History |> Option.exists (fun h -> h.Failures > 0)) |> List.length
            let seen = cs |> List.filter _.History.IsSome |> List.length
            let runs = plural tests.Runs "test run"
            $" Of {runs} read, {seen} of the tests ran and {failing} failed at least once."
    $"{count} ({frameworks}), {parameterized} parameterized, {skipped} skipped, {bare} without an assertion.{history} The JSON output lists each test with its runner name, traits, assertions, skip, timeout, source hash, run history and the production functions it refers to."

let similarTestsIntro (limits: Limits) =
    let minS = (Thresholds.get limits "similar-tests" "min-similarity").ToString CultureInfo.InvariantCulture
    "Pairs of tests that read alike: the cosine of their TF-IDF word vectors over their names, assertions and text, 1 for the same words. "
    + $"Pairs at or over {minS} are listed, closest first. Read both: the same checks on the same case make one of them redundant, and the same checks on different inputs belong in one parameterized test."

let unreachedIntro =
    "Production functions no test refers to, directly or through other code. Calls are resolved by name, and a name several functions share counts as reaching each, so no test can reach these by name. Reflection and code outside the analyzed files can't be seen."

let private testLabel (c: TestCase) = $"{code c.Id} ({c.Place.Path}:{c.Place.Line})"

let renderTests (r: AnalysisResult) top =
    let t = r.Tests
    "## Tests

"
    + if t.Cases.IsEmpty then $"_{noTests}_

"
      else
          testsOverview t + "

"
          + "### Similar tests

" + similarTestsIntro r.Thresholds + "

"
          + (if t.Similar.IsEmpty then "_none_
"
             else
                 "| Similarity | Test | Similar test |
|---|---|---|
"
                 + (t.Similar |> List.truncate top |> List.map (fun s -> $"| {fixed2 s.Similarity} | {cell (testLabel s.A)} | {cell (testLabel s.B)} |
") |> lines)
                 + if t.Similar.Length > top then $"
{t.Similar.Length - top} more in the JSON output.
" else "")
          + "
### Not reached by tests

"
          + (if t.Unreached.IsEmpty then "_none_
"
             else
                 unreachedIntro + "

"
                 + lines (t.Unreached |> List.truncate defaultTop |> List.map (fun p -> $"- {place p}
"))
                 + if t.Unreached.Length > defaultTop then $"
and {t.Unreached.Length - defaultTop} more; use `--format json` for all.
" else "")
          + "
"

// --- cleanup and lint ----------------------------------------------------

let private capped (ls: string list) =
    lines (List.truncate defaultTop ls)
    + if ls.Length > defaultTop then $"\nand {ls.Length - defaultTop} more; use `--format json` for all.\n" else ""

let private functionLine (c: CleanupEntry) = $"- {code c.Name} ({c.Path}:{c.Line})\n"

let private cleanupPart title (ls: string list) = if ls.IsEmpty then "" else $"### {title}\n\n{capped ls}\n"

let renderCleanup (c: CleanupCandidates) =
    "## Cleanup candidates\n\n"
    + if c.UnusedPrivate.IsEmpty && c.UnusedPublic.IsEmpty then "_none_\n\n"
      else
          "No mention of these was found in the analyzed files. Reflection, serializers and outside callers can't be seen, so check public methods before removing them.\n\n"
          + cleanupPart "Unused private methods" (c.UnusedPrivate |> List.map functionLine)
          + cleanupPart "Unreferenced public methods" (c.UnusedPublic |> List.map functionLine)

let lintsIntro =
    "Idioms that have a simpler form, likely bugs and needless work. Set a rule's level, or turn it off, with \"linters\" in .dotnet-metrics.json; "
    + "put a `// dotnet-metrics:ignore` comment before a definition or statement to leave it out."

let private lintLine (l: LintFinding) =
    let at = code $"{l.Path}:{l.Line}"
    $"- {at} {l.Level} {code l.Rule}: {l.Message}\n"

let renderLints (ls: LintFinding list) =
    "## Lint findings\n\n" + if ls.IsEmpty then "_none_\n\n" else lintsIntro + "\n\n" + capped (ls |> List.map lintLine) + "\n"

// --- the numbers --------------------------------------------------------

let renderErrors (errors: FileError list) =
    if errors.IsEmpty then ""
    else "## Files not analyzed\n\n" + (errors |> List.sortBy _.Path |> List.map (fun e -> $"- {code e.Path}: {e.Error}\n") |> lines) + "\n"

let summaryRows (s: Summary) (queue: QueueEntry list) =
    let severity b = queue |> List.filter (fun e -> e.Severity = b) |> List.length |> string
    [ "Critical findings", severity Critical
      "Warnings", severity Warning
      "Files", string s.Files
      "Files not analyzed", string s.Unreadable
      "Lines of code", string s.Loc
      "Source lines", string s.Sloc
      "Comment lines", string s.Cloc
      "Functions", string s.Functions
      "Total cyclomatic complexity", string s.Cyclomatic
      "Average cyclomatic complexity per function", fmtOpt s.AvgCyclomatic
      "Total cognitive complexity", string s.Cognitive
      "Average maintainability index (comment-free)", fmtOpt s.AvgMaintainability
      "Average instability", fmtOpt s.AvgInstability
      "Average entropy per file", fmtOpt s.AvgEntropy
      "Average redundancy per file", fmtOpt s.AvgRedundancy
      "Near-duplicate pairs", string s.Duplicates
      "Abstraction opportunities", s.Abstractions |> Option.map string |> Option.defaultValue "skipped"
      "Shared statement runs", s.SharedRuns |> Option.map string |> Option.defaultValue "skipped"
      "Cloned definitions", string s.Clones
      "Clone families", string s.CloneFamilies
      "Exact repeated body groups", string s.RepeatedBodies
      "Qualifier-differing body groups", string s.QualifiersDifferBodies
      "Field-renamed body groups", string s.FieldRenamedBodies
      "Parameterized body groups", string s.ParameterizedBodies
      "Property copy runs", string s.PropertyRuns
      "Tests", string s.Tests
      "Similar test pairs", string s.SimilarTests
      "Lint findings", string s.Lints ]

/// Each kind of file left out, as a lead-in and its rules, most files first.
let leftOutLines (l: LeftOut) =
    let line (counts: Map<string, int>) noun suffix =
        let total = counts |> Map.values |> Seq.sum
        if total = 0 then None
        else Some ($"Left out {plural total noun}{suffix}", counts |> Map.toList |> List.sortBy (fun (rule, n) -> -n, rule))
    List.choose id [ line l.Generated "generated file" ""; line l.Excluded "file" " on request" ]

let renderLeftOut (l: LeftOut) =
    leftOutLines l
    |> List.map (fun (lead, rules) ->
        let parts = rules |> List.map (fun (rule, n) -> $"{code rule} ({n})")
        $"{lead}: " + String.concat " · " parts + ".\n\n")
    |> lines

let renderSummary s queue =
    "## Summary\n\n| Metric | Value |\n|---|---|\n" + (summaryRows s queue |> List.map (fun (l, v) -> $"| {l} | {v} |\n") |> lines)

let renderFiles (files: FileMetrics list) =
    "## Files\n\n| File | LOC | SLOC | Cyclomatic | Cognitive | Halstead V | Maintainability | Instability |\n|---|---|---|---|---|---|---|---|\n"
    + (files
       |> List.sortBy _.Path
       |> List.map (fun f ->
           $"| {cell f.Path} | {f.Loc.Loc} | {f.Loc.Sloc} | {f.Cyclomatic} | {f.Cognitive} | {fmt f.Halstead.Volume} | {fmtOpt (f.Maintainability |> Option.map _.WithoutComments)} | {fmtOpt f.Instability} |\n")
       |> lines)

let renderArchitecture (files: FileMetrics list) (edges: (string * string) list) =
    "## Architecture\n\n### Coupling\n\n| File | Efferent (Ce) | Afferent (Ca) | Instability | Band |\n|---|---|---|---|---|\n"
    + (files
       |> List.sortBy _.Path
       |> List.map (fun f -> $"| {cell f.Path} | {f.EfferentCoupling} | {f.AfferentCoupling} | {fmtOpt f.Instability} | {f.InstabilityBand} |\n")
       |> lines)
    + "\n### Dependencies\n\n"
    + if edges.IsEmpty then "_no internal dependencies_\n"
      else edges |> List.sort |> List.map (fun (a, b) -> $"- {code a} -> {code b}\n") |> lines

let thresholdRows (limits: Limits) =
    let get = Thresholds.get limits
    let over label k = label, "> " + fmt (get k "warning"), "> " + fmt (get k "critical")
    [ over "Cyclomatic complexity" "cyclomatic"
      over "Cognitive complexity" "cognitive"
      over "Nesting depth" "nesting"
      over "Function source lines" "lines"
      over "Function parameters" "params"
      "Maintainability index (comment-free)", "<= " + fmt (get "maintainability" "warning"), "< " + fmt (get "maintainability" "critical")
      over "File source lines" "file-lines"
      over "File dependencies" "efferent"
      "Hotspot risk (at least " + fmt (get "hotspot" "min-changes") + " changes)", ">= " + fmt (get "hotspot" "warning"), ">= " + fmt (get "hotspot" "critical") ]

let renderThresholds (r: AnalysisResult) =
    "## Thresholds\n\n| Rule | Warning | Critical |\n|---|---|---|\n"
    + (thresholdRows r.Thresholds |> List.map (fun (l, w, c) -> $"| {l} | {w} | {c} |\n") |> lines)

let render (r: AnalysisResult) top =
    "# Code Metrics Report\n\n"
    + renderSummary r.Summary r.Queue
    + "\n"
    + renderLeftOut r.LeftOut
    + renderErrors r.Errors
    + renderSinceBaseline r.SinceBaseline top
    + renderQueue r.Queue top
    + "\n"
    + renderHotspots r
    + renderUnusual r
    + renderUnusualFiles r
    + renderDuplicates r top
    + renderClones r top
    + renderRepeatedBodies r top
    + renderParameterizedBodies r top
    + renderPropertyRuns r top
    + renderAbstractions r top
    + renderSharedRuns r top
    + renderTests r top
    + renderCleanup r.Cleanup
    + renderLints r.Lints
    + renderFiles r.Files
    + "\n"
    + renderArchitecture r.Files r.Edges
    + "\n"
    + renderThresholds r

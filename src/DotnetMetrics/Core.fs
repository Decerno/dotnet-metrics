/// The entry point: turn a project's C# and F# source into a metrics report.
/// analyzeSource computes every metric for one file; analyzeFiles resolves
/// coupling and the call graph across files and rolls the project up.
module DotnetMetrics.Core

open System.IO
open FSharpPlus

let private average (xs: float list) = if xs.IsEmpty then None else Some (List.average xs)

/// The lines a definition's named helpers span, which are theirs; its first
/// line stays its own.
let private helperLines (u: ParsedUnit) =
    u.Helpers |> List.collect (fun lines -> [ max lines.FromLine (u.Line + 1) .. lines.ToLine ]) |> Set.ofList

let private unitLocs (u: ParsedUnit) (classes: LineClass array) =
    let theirs = helperLines u
    Loc.tally [ for n in max 1 u.Line .. min u.EndLine classes.Length do
                    if not (theirs.Contains n) then yield classes[n - 1] ]

let private scopeIndex volume g lines (locs: Locs) =
    Maintainability.index volume g lines (Maintainability.commentWeight locs.Loc locs.Cloc)

let private functionMetrics (classes: LineClass array) (u: ParsedUnit) : FunctionMetrics =
    let h = Halstead.calculate u.Operators u.Operands
    let cc = Cyclomatic.complexity u.Decisions
    let locs = unitLocs u classes
    { Name = (if u.Container = "" then u.Name else u.Container + "." + u.Name)
      SimpleName = u.Name
      Kind = u.Kind
      Container = u.Container
      FieldOwner = u.FieldOwner
      FieldsDeclaredIn = u.FieldsDeclaredIn
      Span = u.Span
      Params = u.Params
      Private = u.Private
      Pinned = u.Pinned
      Fixture = u.Fixture
      Lloc = u.Lloc
      Cyclomatic = cc
      Cognitive = Cognitive.complexity u.Flow
      Nesting = Cognitive.maxNesting u.Flow
      Halstead = h
      Locs = locs
      CompressedSize = Compression.sizeOf u.Tokens
      Maintainability = scopeIndex h.Volume (float cc) (float locs.Sloc) locs
      CallCounts = None
      Tokens = u.Tokens
      BodyTokens = u.BodyTokens
      Forwards = u.Forwards
      Spellings = u.Spellings
      Term = u.Term
      References = u.References
      TestFacts = u.TestFacts }

/// A file's index is the original formula over the average volume, complexity
/// and size of its definitions, plus its own comment ratio; summing them would
/// make it a measure of how long the file is.
let private fileIndex (fns: FunctionMetrics list) volume locs =
    match fns |> List.filter (fun f -> f.Halstead.Length > 0) with
    | [] -> None
    | measured ->
        scopeIndex volume (measured |> List.averageBy (_.Cyclomatic >> float)) (measured |> List.averageBy (_.Locs.Sloc >> float)) locs

let private measure (lang: Language.Adapter) (marks: Set<string>) (resolved: Resolved) (path: string) (source: string) : MeasuredFile =
    let parsed = lang.Parse marks resolved path source
    let locs = Loc.tally parsed.Classes
    let fns = parsed.Units |> List.map (functionMetrics parsed.Classes)
    let fileH = Halstead.average (fns |> List.map _.Halstead)
    let words = Entropy.words source
    { Path = path
      Language = lang.Id
      Namespaces = parsed.Namespaces
      Imports = parsed.Imports
      Declares = parsed.Declares
      Mentions = parsed.Mentions
      Loc = locs
      Functions = fns
      Values = parsed.Values |> List.map (functionMetrics parsed.Classes)
      Halstead = fileH
      Lloc = fns |> List.sumBy _.Lloc
      Cyclomatic = Cyclomatic.fileComplexity parsed.TopDecisions (fns |> List.map _.Cyclomatic)
      Cognitive = Cognitive.complexity parsed.TopFlow + (fns |> List.sumBy _.Cognitive)
      Maintainability = fileIndex fns fileH.Volume locs
      Entropy = Entropy.entropy words
      WordCounts = words |> List.countBy id |> Map.ofList
      CompressedSize = Compression.sizeOf parsed.Tokens
      Redundancy = Compression.redundancy parsed.Tokens
      Context = ()
      Words = List.length words
      Ignores = parsed.Ignores
      Lints = parsed.Lints }

/// One file's metrics, with marks the attributes that make a definition a
/// test, and resolved what its project's type check settled.
let analyzeSourceWith (marks: Set<string>) (resolved: Resolved) (path: string) (source: string) : MeasuredFile =
    let lang =
        match Language.ofPath path with
        | Some l -> l
        | None -> failwith $"not a language we analyze: {path}"
    LargeStack.run (fun () -> measure lang marks resolved path source)

let analyzeSource path source = analyzeSourceWith Syntax.testAttributes Resolved.none path source

/// What the searches for copies found.
type CopyFindings =
    { Duplicates: Duplicate list
      Clones: Clone list
      CloneFamilies: CloneFamily list
      RepeatedBodies: RepeatedBody list
      ParameterizedBodies: ParameterizedBody list
      /// None when they were not looked for.
      Abstractions: Abstractions.Found option }

let summarize (files: FileMetrics list) (errors: FileError list) (copies: CopyFindings) (tests: TestInventory) (lints: LintFinding list) : Summary =
    let bodies how = copies.RepeatedBodies |> List.filter (fun g -> g.Match = how) |> List.length
    let fns = files |> List.collect _.Functions
    let code = files |> List.filter (fun f -> not f.Context.Test)
    { Files = files.Length
      Unreadable = errors.Length
      Loc = files |> List.sumBy _.Loc.Loc
      Sloc = files |> List.sumBy _.Loc.Sloc
      Cloc = files |> List.sumBy _.Loc.Cloc
      Functions = fns.Length
      Cyclomatic = files |> List.sumBy _.Cyclomatic
      Cognitive = files |> List.sumBy _.Cognitive
      AvgCyclomatic = fns |> List.map (_.Cyclomatic >> float) |> average
      AvgMaintainability = files |> List.choose (_.Maintainability >> Option.map _.WithoutComments) |> average
      AvgInstability = files |> List.choose _.Context.Coupling.Instability |> average
      AvgEntropy = code |> List.map _.Entropy |> average
      AvgRedundancy = code |> List.choose _.Redundancy |> average
      Duplicates = copies.Duplicates.Length
      Abstractions = copies.Abstractions |> Option.map _.Recurring.Length
      SharedRuns = copies.Abstractions |> Option.map _.Runs.Length
      Clones = copies.Clones.Length
      CloneFamilies = copies.CloneFamilies.Length
      RepeatedBodies = bodies Exact
      QualifiersDifferBodies = bodies QualifiersDiffer
      FieldRenamedBodies = bodies FieldsRenamed
      ParameterizedBodies = copies.ParameterizedBodies.Length
      Tests = tests.Cases.Length
      TestFiles = tests.Cases |> List.distinctBy _.Place.Path |> List.length
      SimilarTests = tests.Similar.Length
      Lints = lints.Length }

/// A function giving a file's hotspot risk, or None with too few changes. Test
/// files aren't hotspots and don't set the scale.
let private riskFn (limits: Limits) (files: FileMetrics list) =
    let code = files |> List.filter (fun f -> not f.Context.Test)
    let maxChanges = code |> List.choose _.Context.Changes |> List.fold max (int limits.ChangesFloor)
    let maxComplexity = code |> List.map _.Cyclomatic |> List.fold max (int limits.ComplexityFloor)
    fun (f: FileMetrics) ->
        match f.Context.Changes with
        | Some c when not f.Context.Test && float c >= limits.MinChanges ->
            Some { Path = f.Path; Changes = c; Complexity = f.Cyclomatic; Risk = Hotspot.risk maxChanges maxComplexity c f.Cyclomatic }
        | _ -> None

/// Directories named test or tests, ending in Test or Tests (My.Lib.Tests,
/// ApiIntegrationTest), or starting with Test and a capital (TestShopAPI).
let defaultTestPaths = [ "test"; "tests"; "**/*Test"; "**/*Tests"; "**/Test[A-Z]*/**" ]

type Options =
    { Root: string
      Exclude: string list
      Ignored: string list
      TestPaths: string list option
      /// Directories, relative to Root, of projects whose project file marks them as tests.
      TestProjects: string list
      /// The calls that count as assertions, Inventory.defaultAssertionPatterns when None.
      AssertionPatterns: string list option
      /// Attributes that mark tests besides Syntax.testAttributes, such as SkippableFact.
      ExtraTestAttributes: string list
      /// Test run files (.trx): each one's path and text.
      TestRuns: (string * string) list
      /// Test run files that could not be read.
      UnreadTestRuns: FileError list
      ApiNamespaces: string list
      ApiPaths: string list
      /// Take test code into near-duplicate, clone and abstraction search, and
      /// score test files' surprisal against each other.
      IncludeTests: bool
      /// Measure generated code too, which Generated would leave out.
      IncludeGenerated: bool
      /// Look for abstraction opportunities.
      Abstractions: bool
      Thresholds: ThresholdOverrides
      Linters: Map<LintRule, LintLevel>
      Churn: Churn option
      History: Commit list option
      /// Identifier counts from files read only for what they refer to.
      Outside: Map<string, int>
      /// Type-check the projects for what syntax would guess.
      Semantic: bool }

let defaultOptions =
    { Root = "."
      Exclude = []
      Ignored = []
      TestPaths = None
      TestProjects = []
      AssertionPatterns = None
      ExtraTestAttributes = []
      TestRuns = []
      UnreadTestRuns = []
      ApiNamespaces = []
      ApiPaths = []
      IncludeTests = false
      IncludeGenerated = false
      Abstractions = true
      Thresholds = Map.empty
      Linters = Map.empty
      Churn = None
      History = None
      Outside = Map.empty
      Semantic = false }

let private isTestPath opts rel =
    Paths.testFile (defaultArg opts.TestPaths defaultTestPaths) rel || Paths.under opts.TestProjects rel

type private Selection = Ignored | ExcludedBy of string | Included

/// Keep the first matching glob so the report credits it once.
let private select opts rel =
    if Paths.ignored opts.Ignored rel then Ignored
    else
        match opts.Exclude |> List.tryFind (fun g -> Paths.globMatch g rel) with
        | Some glob -> ExcludedBy glob
        | None -> Included

/// History can include deleted files, so apply the walk's path rules without reading them.
let private codePath opts path =
    let rel = Paths.relative opts.Root path
    (Language.ofPath path).IsSome
    && not (Paths.underSkippedDirectory rel)
    && select opts rel = Included
    && (opts.IncludeGenerated || (Generated.byPath rel).IsNone)
    && not (isTestPath opts rel)

/// The file with change made to each function and value.
let private withDefinitions change (f: FileData<_>) =
    { f with Functions = List.map change f.Functions; Values = List.map change f.Values }

/// [from, to] for each file mentioning a type or module another declares, where
/// that file's namespace is visible: shared, imported, enclosing, or global.
let dependencyEdges (files: MeasuredFile list) =
    let declaredBy =
        files
        |> List.collect (fun f -> f.Declares |> List.map (fun d -> d, f))
        |> List.groupBy fst
        |> Map.ofList
        |> Map.map (fun _ xs -> List.map snd xs)
    // VB finds a type whatever case it is written in; C# and F# only as declared
    let declaredByLower =
        declaredBy |> Map.toList |> List.groupBy (fst >> Syntax.nameKey SourceLanguage.VisualBasic) |> List.map (fun (k, xs) -> k, xs |> List.collect snd) |> Map.ofList
    let visible (a: MeasuredFile) (b: MeasuredFile) =
        let enclosing = a.Namespaces |> List.collect (fun ns -> let parts = ns.Split '.' in [ for i in 1 .. parts.Length -> String.concat "." parts[.. i - 1] ])
        let scope = (enclosing @ a.Imports) |> List.map (Syntax.nameKey a.Language) |> Set.ofList
        b.Namespaces.IsEmpty || b.Namespaces |> List.exists (Syntax.nameKey a.Language >> scope.Contains)
    let declaring (a: MeasuredFile) name =
        if Syntax.caseInsensitive a.Language then Map.tryFind (Syntax.nameKey a.Language name) declaredByLower else Map.tryFind name declaredBy
        |> Option.defaultValue []
    [ for a in files do
          for KeyValue (name, _) in a.Mentions do
              for b in declaring a name do
                  if b.Path <> a.Path && visible a b then yield a.Path, b.Path ]
    |> List.distinct

/// Move the measurements into the project without retaining the input record.
let private linked (f: MeasuredFile) context : FileMetrics =
    { Path = f.Path
      Language = f.Language
      Namespaces = f.Namespaces
      Imports = f.Imports
      Declares = f.Declares
      Mentions = f.Mentions
      Loc = f.Loc
      Functions = f.Functions
      Values = f.Values
      Halstead = f.Halstead
      Lloc = f.Lloc
      Cyclomatic = f.Cyclomatic
      Cognitive = f.Cognitive
      Maintainability = f.Maintainability
      Entropy = f.Entropy
      WordCounts = f.WordCounts
      CompressedSize = f.CompressedSize
      Redundancy = f.Redundancy
      Words = f.Words
      Ignores = f.Ignores
      Lints = f.Lints
      Context = context }

/// Test files have their own vocabulary. Keep input order when joining the
/// two groups' scores back to their measurements.
let linkFiles (opts: Options) (files: MeasuredFile list) =
    let edges = dependencyEdges files
    let coupling = Coupling.byPath edges
    let classified = files |> List.map (fun f -> f, isTestPath opts (Paths.relative opts.Root f.Path))
    let tests, code = classified |> List.partition snd
    let scored (group: (MeasuredFile * bool) list) =
        List.zip (group |> List.map (fun (f, _) -> f.Path)) (Entropy.surprisals (group |> List.map (fun (f, _) -> f.WordCounts)))
    let scores = scored code @ (if opts.IncludeTests then scored tests else []) |> Map.ofList
    let link (f: MeasuredFile, isTest) =
        let context =
            { Coupling = coupling f.Path
              Test = isTest
              Changes = opts.Churn |> Option.map (fun c -> Map.tryFind f.Path c.Counts |> Option.defaultValue 0)
              Surprisal = Map.tryFind f.Path scores |> Option.flatten }
        let file = linked f context
        if isTest then withDefinitions (fun fn -> { fn with Kind = DefinitionKind.Test }) file else file
    edges, List.map link classified

/// The definitions near-duplicate, clone and abstraction search compare: test code only
/// when inTests.
let private copyCandidates inTests (files: FileMetrics list) =
    [ for f in files do
          // Reports show a site by path, line and name: overloads on one line
          // get their column too.
          let key (fn: FunctionMetrics) = struct (fn.Line, fn.Name)
          let definitions = f.Functions @ f.Values
          let shared = definitions |> List.countBy key |> List.filter (fun (_, n) -> n > 1) |> List.map fst |> set
          for fn in definitions do
              if inTests || fn.Kind <> DefinitionKind.Test then
                  let place = Place.ofFunction f.Path fn
                  yield f, fn, (if shared.Contains (key fn) then { place with Name = $"{fn.Name} [column {fn.Column}]" } else place) ]

let private clones (limits: Limits) candidates =
    Clones.analyzeAll
        { Window = int limits.WindowTokens
          MinDensity = limits.MinDensity
          MinSharedWindows = fun language -> int (Clones.sharedWindows limits language)
          MinEntropy = limits.MinEntropy }
        [ for (f: FileMetrics), (fn: FunctionMetrics), place in candidates ->
              { Clones.Place = place; Clones.Language = f.Language; Clones.Tokens = fn.BodyTokens } ]

/// The repeated bodies to report, those outside every parameterized group,
/// and the seeds for the statement run search.
type private RepeatedFindings =
    { Reported: RepeatedBody list
      Seeds: RepeatedBody list
      Parameterized: ParameterizedBody list }

let private repeatedBodies (limits: Limits) candidates : RepeatedFindings =
    let minimum = int limits.RepeatedTokens
    let bodies: (FunctionMetrics * RepeatedBodies.Body) list =
        [ for (f: FileMetrics), (fn: FunctionMetrics), place in candidates ->
              fn,
              { RepeatedBodies.Place = place
                RepeatedBodies.Container = fn.FieldOwner
                RepeatedBodies.DeclaredIn = fn.FieldsDeclaredIn
                RepeatedBodies.Language = f.Language
                RepeatedBodies.SelfQualifiers = (Language.forLanguage f.Language).SelfQualifiers
                RepeatedBodies.Tokens = fn.BodyTokens
                RepeatedBodies.Spellings = fn.Spellings } ]
    let found = RepeatedBodies.find minimum (List.map snd bodies)
    // a forwarder's arguments make it long, and a method taking the call as
    // well would need them all again
    let parameterized =
        bodies
        |> List.filter (fun (fn, _) -> not fn.Forwards)
        |> List.map snd
        |> RepeatedBodies.parameterizedGroups (int limits.ParameterizedTokens)
    { Reported = RepeatedBodies.outside parameterized found.Groups; Seeds = found.Seeds; Parameterized = parameterized }

let private nearDuplicates (limits: Limits) candidates =
    Compression.verifyPairs limits.MinTokenOverlap limits.MinOrderedOverlap
        [ for (f: FileMetrics), (fn: FunctionMetrics), place in candidates ->
              { Compression.Place = place; Compression.Language = f.Language; Compression.Tokens = fn.Tokens } ]
        limits.MaxDistance
        (Compression.minimumTokens limits >> int)

/// Window matches name particular lines. Whole-definition matches also
/// reach short or low-entropy code. Pair a repeated body with one reference
/// copy per group to avoid a quadratic expansion of common idioms.
let private runSeeds languageOf (clones: Clone list) (duplicates: Duplicate list) (repeated: RepeatedBody list) =
    let span (p: Place) = [ p.Span.Lines ]
    let entire a b : StatementRuns.Seed = { A = a; ALines = span a; B = b; BLines = span b }
    [ for c in clones do
          for p in c.Partners do
              yield ({ A = c.Place; ALines = p.OwnLines; B = p.Place; BLines = p.PartnerLines }: StatementRuns.Seed)
      for d in duplicates do
          if languageOf d.A.Path = languageOf d.B.Path then yield entire d.A d.B
      for group in repeated do
          for other in group.Definitions.Tail do yield entire group.Definitions.Head other ]

let private withoutTerms file = withDefinitions (fun fn -> { fn with Term = None }) file

let private withoutTestTerms = withDefinitions (fun fn -> if fn.Kind = DefinitionKind.Test then { fn with Term = None } else fn)

/// The files, the files that couldn't be read, and how many files each
/// generated-code rule left out, none with includeGenerated. With terms, each file's source hash goes in
/// hashes; without, its terms are dropped as soon as it is measured.
let private load root includeGenerated (marks: Set<string>) (resolved: Map<string, Resolved>) (hashes: System.Collections.Concurrent.ConcurrentDictionary<string, int64> option) (loaders: (string * (unit -> string)) list) =
    let outcome (path, read: unit -> string) =
        match (if includeGenerated then None else Generated.byPath (Paths.relative root path)) with
        | Some rule -> Choice3Of3 rule
        | None ->
            try
                let source = read ()
                match (if includeGenerated then None else Generated.bySource path source) with
                | Some rule -> Choice3Of3 rule
                | None ->
                    let measured = analyzeSourceWith marks (resolved.TryFind path |> Option.defaultValue Resolved.none) path source
                    match hashes with
                    | Some h ->
                        h[path] <- Fnv.text Fnv.offset source
                        Choice1Of3 measured
                    | None -> Choice1Of3 (withoutTerms measured)
            with e -> Choice2Of3 { Path = path; Error = e.Message }
    // files are measured one per core, and kept in the order given
    let loaders = Array.ofList loaders
    let measured = Array.zeroCreate loaders.Length
    let cores = System.Threading.Tasks.ParallelOptions (MaxDegreeOfParallelism = System.Environment.ProcessorCount)
    System.Threading.Tasks.Parallel.For (0, loaders.Length, cores, fun i -> measured[i] <- outcome loaders[i]) |> ignore
    let outcomes = List.ofArray measured
    List.choose (function Choice1Of3 f -> Some f | _ -> None) outcomes,
    List.choose (function Choice2Of3 e -> Some e | _ -> None) outcomes,
    List.choose (function Choice3Of3 rule -> Some rule | _ -> None) outcomes |> List.countBy id |> Map.ofList

let private timed stage f = Timing.timed stage f

let private untestedNote = "No test reaches it: cover it before refactoring."

/// The queue with a note on each function no test reaches.
let private withTestNotes (unreached: Place list) (queue: QueueEntry list) =
    let places = unreached |> List.map (fun p -> p.Path, p.Line, p.Name) |> Set.ofList
    queue
    |> List.map (fun e -> if e.Kind <> QueueKind.File && places.Contains (e.Path, e.Line, e.Name) then { e with Actions = e.Actions @ [ untestedNote ] } else e)

/// Analyze with what the type checks settled, by file path.
let private analyzeResolved (resolved: Map<string, Resolved>) loaders (opts: Options) : AnalysisResult =
    let marks = opts.ExtraTestAttributes |> List.map Syntax.attributeName |> Set.ofList |> Set.union Syntax.testAttributes
    let hashes = if opts.Abstractions then Some (System.Collections.Concurrent.ConcurrentDictionary<string, int64> ()) else None
    let files, errors, generated = timed "load" (fun () -> load opts.Root opts.IncludeGenerated marks resolved hashes loaders)
    let edges, files =
        timed "annotate" (fun () ->
            let edges, files = linkFiles opts files
            edges,
            files
            // test code is searched for abstractions only when copies in it are looked for
            |> List.map (if opts.IncludeTests then id else withoutTestTerms)
            |> CallGraph.annotate)
    let links = timed "test-links" (fun () -> CallGraph.testLinks files)
    let runs, runErrors =
        opts.TestRuns
        |> List.map (fun (path, xml) -> try Choice1Of2 (Trx.read xml) with e -> Choice2Of2 { Path = path; Error = e.Message })
        |> List.partitionMap id
    let errors = errors @ opts.UnreadTestRuns @ runErrors
    let tests =
        [ for f in files do
              for fn in f.Functions do
                  match fn.TestFacts with
                  | Some t -> yield! Inventory.runnerNames TestProjects.assemblyOf f.Path t
                  | None -> () ]
        |> set
    let history = Trx.history tests runs
    let patterns = defaultArg opts.AssertionPatterns Inventory.defaultAssertionPatterns
    let cases = Inventory.cases patterns links.Refers history TestProjects.assemblyOf files
    let files = Inventory.withTestLints patterns cases files
    let limits = Thresholds.withDefaults opts.Thresholds
    let riskOf = riskFn limits files
    let z = limits.UnusualZ
    let cleanup =
        { UnusedPrivate = Cleanup.unusedPrivate files
          UnusedPublic = Cleanup.unusedPublic files opts.Outside opts.Root opts.ApiNamespaces opts.ApiPaths }
    let (queue, cleanup, lints), hotspots =
        timed "queue" (fun () ->
            let entries, hotspots = Queue.build limits files riskOf
            Ignore.reviewed entries cleanup files opts.Linters, hotspots)
    let candidates = copyCandidates opts.IncludeTests files
    let repeated = timed "repeated-bodies" (fun () -> repeatedBodies limits candidates)
    let duplicates = timed "duplicates" (fun () -> nearDuplicates limits candidates)
    let clones, matches, families = timed "clones" (fun () -> clones limits candidates)
    let found =
        if not opts.Abstractions then None
        else
            let search: Abstractions.Search =
                { MinSize = int limits.MinSize; MaxArity = int limits.MaxArity; MinUses = int limits.MinUses; MaxResults = int limits.MaxResults }
            let read = dict loaders
            let units =
                [| for _, fn, place in candidates do
                       match fn.Term with
                       | Some term -> place, term
                       | None -> () |]
            // a file changed since it was measured would show the wrong text
            let unchanged path =
                let source = read[path] ()
                if Fnv.text Fnv.offset source <> hashes.Value[path] then failwith $"{path} changed after it was read"
                source
            let languages = files |> List.map (fun f -> f.Path, f.Language) |> dict
            let languageOf path = languages[path]
            let patternSyntax path = (Language.forLanguage (languageOf path)).Patterns
            let seeds = runSeeds languageOf clones duplicates repeated.Seeds
            Some (timed "abstractions" (fun () -> Abstractions.opportunities search seeds units unchanged patternSyntax))
    // the terms are only for the search: the rest of the run needn't hold them
    let files = if opts.Abstractions then List.map withoutTerms files else files
    let tests =
        { Cases = cases
          Runs = runs.Length
          Similar = timed "similar-tests" (fun () -> TestSimilarity.pairs limits.MinSimilarity (int limits.MaxNeighbours) cases)
          Unreached = links.Unreached }
    let copies: CopyFindings =
        { Duplicates = duplicates
          Clones = clones
          CloneFamilies = families
          RepeatedBodies = repeated.Reported
          ParameterizedBodies = repeated.Parameterized
          Abstractions = found }
    { Files = files
      Errors = errors
      Edges = edges
      Summary = summarize files errors copies tests lints
      LeftOut = { Generated = generated; Excluded = Map.empty }
      Queue = withTestNotes links.Unreached queue
      Hotspots = hotspots
      UnusualChanges = opts.History |> Option.map (fun h -> { Examined = h.Length; Unusual = Entropy.unusualChanges h z })
      UnusualFiles =
        let unusual test = Entropy.unusualFiles test (files |> List.filter (fun f -> f.Context.Test = test) |> List.map (fun f -> f.Path, f.Context.Surprisal, f.Words)) z
        unusual false @ (if opts.IncludeTests then unusual true else []) |> List.sortBy (fun f -> -f.Z)
      Duplicates = duplicates
      Abstractions = found |> Option.map _.Recurring
      SharedRuns = found |> Option.map _.Runs
      Clones = clones
      CloneMatches = matches
      CloneFamilies = families
      RepeatedBodies = repeated.Reported
      ParameterizedBodies = repeated.Parameterized
      IncludeTests = opts.IncludeTests
      Tests = tests
      Cleanup = cleanup
      Lints = lints
      Churn = opts.Churn
      Thresholds = limits
      SinceBaseline = None
      Semantic = None }

let analyzeLoaded loaders (opts: Options) : AnalysisResult = analyzeResolved Map.empty loaders opts

let analyzeFiles (sources: (string * string) list) opts =
    analyzeLoaded (sources |> List.map (fun (p, s) -> p, (fun () -> s))) opts

/// Every file under dir, as the analyzer writes paths, leaving out hidden
/// directories, bin, obj and packages. Directory links aren't followed, so a
/// link loop can't list a file twice.
let private filesUnder (dir: string) =
    let rec walk (d: string) =
        seq {
            for f in Directory.EnumerateFiles d do
                yield f
            for sub in Directory.EnumerateDirectories d do
                let name = Path.GetFileName sub
                let link = File.GetAttributes(sub).HasFlag FileAttributes.ReparsePoint
                if not link && not (Paths.skippedDirectory name) then
                    yield! walk sub
        }
    walk dir
    |> Seq.map (fun f -> Paths.prefixed dir (Path.GetRelativePath(dir, f).Replace ('\\', '/')))
    |> List.ofSeq

let private sources files = files |> List.filter (Language.ofPath >> Option.isSome) |> List.sort

/// Every C#, F# and VB file under dir, as filesUnder lists them.
let sourceFiles dir = sources (filesUnder dir)

let private parentOf (path: string) =
    match path.LastIndexOf '/' with
    | -1 -> ""
    | i -> path.Substring (0, i)

/// The directories, relative to dir, of the test projects among files.
let private testProjectsAmong dir projects =
    projects
    |> List.filter (fun p -> try TestProjects.isTestProject (File.ReadAllText p) with _ -> false)
    |> List.map (Paths.relative dir >> parentOf)
    |> List.distinct

/// What the type checks settled, before it is known which files are analyzed.
type private TypeChecks =
    { Projects: int
      Failures: ProjectFailure list
      /// By the path of an included file.
      Resolved: Map<string, Resolved>
      /// Included files with type errors in some project's check; another project may still have checked them.
      TypeErrors: Set<string>
      Settled: int
      Overturned: Overturned list }

/// Type-check the projects among candidates, keeping the facts of the included files.
let private typeCheck (dir: string) (candidates: string list) (included: string list) : TypeChecks =
    let found, projects = Semantic.load candidates
    let fullPaths = included |> List.map (fun p -> Path.GetFullPath p, p) |> Map.ofList
    let facts = Projects.Checked.agreed found |> Map.toList |> List.choose (fun (full, f) -> fullPaths.TryFind full |> Option.map (fun p -> p, { f with Projects.FileFacts.Path = p }))
    { Projects = projects
      Failures = found.Failures |> List.map (fun f -> { f with Project = Path.GetRelativePath(Path.GetFullPath dir, f.Project).Replace ('\\', '/') })
      Resolved = facts |> List.map (fun (p, f) -> p, Projects.Checked.resolved f) |> Map.ofList
      TypeErrors = found.TypeErrors |> Seq.choose fullPaths.TryFind |> Set.ofSeq
      Settled = facts |> List.sumBy (fun (_, f) -> f.Places.Count)
      Overturned =
        facts
        |> List.collect (snd >> Projects.Checked.overturned)
        |> List.sortBy (fun o -> o.Path, o.Line, o.Column) }

/// The load as reported, once the analysis says which files it read.
let private semanticLoad (checks: TypeChecks) (files: FileMetrics list) : SemanticLoad =
    let checkable = files |> List.map _.Path
    let guessed = checkable |> List.filter (checks.Resolved.ContainsKey >> not)
    { Projects = checks.Projects
      Failures = checks.Failures
      FilesChecked = checkable.Length - guessed.Length
      FilesGuessed = guessed.Length
      FilesWithTypeErrors = guessed |> List.filter checks.TypeErrors.Contains |> List.length
      Settled = checks.Settled
      Overturned = checks.Overturned }

/// Analyze every source file under a directory. Excluded files are still read
/// for what they refer to, so code only they call isn't reported unused; what
/// git ignores isn't read at all. Files under a test project are tests, besides
/// those the test paths name. With --semantic, a project file ignored or
/// excluded isn't loaded; one kept is checked whole, its excluded sources
/// included, but those get no facts.
let analyzeDirWithHistory dir (opts: Options) history =
    let files = filesUnder dir
    let projects = files |> List.filter (Projects.languageOf >> Option.isSome)
    let opts = { opts with Root = dir; TestProjects = testProjectsAmong dir projects }
    let opts = { opts with History = history (codePath opts) }
    let excluded, included =
        sources files
        |> List.choose (fun p ->
            match select opts (Paths.relative dir p) with
            | Ignored -> None
            | ExcludedBy glob -> Some (Choice1Of2 (p, glob))
            | Included -> Some (Choice2Of2 p))
        |> List.partitionMap id
    let outside =
        excluded
        |> List.choose (fun (p, _) ->
            try
                let text = File.ReadAllText p
                Some (System.Text.RegularExpressions.Regex.Matches (text, "[A-Za-z_][A-Za-z0-9_]*") |> Seq.countBy _.Value |> Map.ofSeq)
            with _ -> None)
        |> List.fold (Map.unionWith (+)) Map.empty
    let checks =
        if opts.Semantic then
            let projects =
                projects |> List.filter (fun p -> select opts (Paths.relative dir p) = Included)
            Some (typeCheck dir projects included)
        else None
    let resolved = checks |> Option.map _.Resolved |> Option.defaultValue Map.empty
    let result = analyzeResolved resolved (included |> List.map (fun p -> p, (fun () -> File.ReadAllText p))) { opts with Outside = outside }
    let result = { result with Semantic = checks |> Option.map (fun c -> semanticLoad c result.Files) }
    let byGlob = excluded |> List.countBy snd |> Map.ofList
    { result with LeftOut = { result.LeftOut with Excluded = byGlob } }

let analyzeDir dir (opts: Options) = analyzeDirWithHistory dir opts (fun _ -> opts.History)

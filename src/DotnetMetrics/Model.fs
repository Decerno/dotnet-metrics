namespace DotnetMetrics

/// A function body reduced to a tree with fixed branching, so cognitive
/// complexity and nesting recurse structurally. See Cognitive.
type Flow =
    | Leaf
    | Seq of head: Flow * tail: Flow
    | If of test: Flow * thenBranch: Flow * elseBranch: Flow
    | Else of Flow
    | Nest of Flow
    | Flat of Flow
    | Deep of Flow

type LineClass =
    | Blank
    | Comment
    | Code

type Band =
    | Fine
    | Warning
    | Critical

type Locs = { Loc: int; Sloc: int; Cloc: int; Blank: int }

type HalsteadMeasures =
    { N1Distinct: int
      N2Distinct: int
      N1: int
      N2: int
      Vocabulary: int
      Length: int
      EstimatedLength: float
      Volume: float
      Difficulty: float
      Effort: float
      Time: float
      Bugs: float }

type MaintainabilityIndex =
    { Index: float
      WithoutComments: float
      CommentWeight: float }

/// A marker covering lines From..To, for every rule (Rules = None) or the named ones.
type IgnoreMarker =
    { Line: int
      Column: int
      From: int
      To: int
      Rules: Set<string> option }

type LintFinding =
    { Path: string
      Line: int
      Column: int
      Rule: string
      Message: string
      Level: string }

/// An argument of a call as written, and whether it is a literal: a number,
/// string, char, bool, null or default.
type Argument = { Text: string; Literal: bool }

/// A call in a test as a language adapter reads it: the expression invoked,
/// its last name, its arguments, and the whole call chain around it with that
/// chain's span, (line, column) at each end.
type Invocation =
    { Callee: string
      Name: string
      Arguments: Argument list
      Chain: string
      Start: int * int
      End: int * int }

/// A test its attributes skip, and the reason they give.
type TestSkip = { Reason: string option }

/// What a language adapter reads off a test: a definition a test attribute
/// marks, or an Expecto or Fuchu test written in a [<Tests>] value.
type TestFacts =
    { /// The fully qualified name test runners give it: namespace, types joined by +, name.
      Id: string
      Attributes: string list
      /// Trait, Category and TestCategory attributes, as name=value.
      Traits: string list
      Parameterized: bool
      Invocations: Invocation list
      Skip: TestSkip option
      /// The time limit its attributes give as a literal, in milliseconds.
      TimeoutMs: int option
      /// Its body holds no statements.
      Empty: bool
      /// FsCheck checks what it returns, so it needs no assertion call.
      ChecksResult: bool
      /// A runner may put the assembly name before its id: a test that is a
      /// whole [<Tests>] value, its name holding no list's label.
      AssemblyPrefixed: bool
      /// Its text, attributes and signature included.
      Source: string }

/// What a term node is, as abstraction search reads it.
[<System.Flags>]
type TermFlags =
    | None = 0us
    /// A local or parameter of the definition: it never stays concrete.
    | Local = 1us
    /// Where it stands, a parameter could take its place: a value, not a name, type or target.
    | Hole = 2us
    /// It declares a local.
    | Binder = 4us
    /// A pattern can start here: an expression, or a statement that leaves no jump or local behind.
    | Root = 8us
    /// Syntax that only wraps its children, such as an argument list: it counts no size.
    | Wrapper = 16us
    /// Its children run one after another, as a block's statements do.
    | Sequence = 32us
    /// Only the locals it leaves to the code after it keep it from being a Root.
    | Declares = 64us
    /// Where a Declares node declares a local that code after it can use.
    | Outlives = 128us
    /// The locals declared under it end with it, as a lambda's parameters do,
    /// unless they are a Declares node's Outlives.
    | Scope = 256us
    /// Written otherwise in the source, as x is null's null: a parameter
    /// can't take its text's place.
    | Respelled = 512us

/// How a language's syntax tree holds successive statements.
type StatementLayout =
    /// As the children of one block.
    | Listed
    /// As a chain of nested sequences, each a statement and the rest, as F# does.
    | Chained

/// Where a node's code is written again in the source, by spans.
[<Struct>]
type Echo = { Start: int; Length: int; CopyStart: int; CopyLength: int }

/// A definition's body as a tree of syntax nodes, in preorder. A node's label
/// is its kind and the words it holds, as an index into Terms.labels; its
/// children follow it.
type Term =
    { Statements: StatementLayout
      Labels: int array
      Children: int array
      Flags: TermFlags array
      /// Each node's span in the source, start and length.
      Starts: int array
      Lengths: int array
      /// Per node, the nodes of the code as written that a rewrite folded
      /// into it, as !(a == b) is a != b: sizes count them.
      Folded: int array
      /// The copies of nodes' code a rewrite dropped, as x += e is
      /// x = x + e: a parameter at a node goes at its copy too.
      Echoes: Echo array }

/// What a body token names. A self qualifier is the this, Me or self before
/// a field, followed by the dot. Only the parameterized comparison reads Call
/// and TypeName: to every other, they are names like Other.
type BodyRole =
    | Other = 0uy
    | Local = 1uy
    | Field = 2uy
    | SelfQualifier = 3uy
    /// The method a call invokes.
    | Call = 4uy
    | TypeName = 5uy
    /// A self qualifier that its declaration names, as F#'s, and so a local too.
    | SelfLocal = 6uy

/// A body token as clone windows read it: a local keeps its name for each
/// window to number. Structure is a local, keyword, literal, bracket or
/// separator, as its language reads them, saying nothing copied alone.
[<Struct>]
type BodyToken =
    { Line: int; Text: string; Role: BodyRole; Structure: bool }
    member t.Local = t.Role = BodyRole.Local || t.Role = BodyRole.SelfLocal
    member t.Qualifies = t.Role = BodyRole.SelfQualifier || t.Role = BodyRole.SelfLocal

/// Whose members a copy reads or writes.
type Receiver =
    /// The current instance, by this, Me, a self identifier or a bare member name.
    | Self
    | Named of string
    /// The object an initializer, a record expression or named constructor
    /// arguments build, by its type as written and where it starts.
    | Created of typeName: string * line: int * column: int

/// One member copied from a receiver to the same-named member of another.
type MemberCopy = { Source: Receiver; Target: Receiver; Member: string }

/// What a statement does to copy runs as it runs, in order.
type CopyStep =
    | Copies of MemberCopy
    /// Between its copies, it may change members of these.
    | Changes of Receiver list

module CopyStep =
    let copies steps = steps |> List.choose (function Copies c -> Some c | Changes _ -> None)

/// A statement of a block as property copy runs read it: the members it
/// copies, the receivers whose members it may change, by assignment or a
/// call, and whether it jumps.
type CopyStatement = { Line: int; EndLine: int; Steps: CopyStep list; Writes: Receiver list; Jumps: bool }

/// Copies of distinct members from one receiver to another in one block,
/// with Gaps other statements between them.
type PropertyRun =
    { Source: Receiver
      Target: Receiver
      Members: string list
      Gaps: int
      FromLine: int
      ToLine: int }

/// One definition as a language adapter reads it.
type ParsedUnit =
    { Name: string
      Kind: string
      Container: string
      Line: int
      Column: int
      EndLine: int
      EndColumn: int
      /// Line ranges of named helpers inside it, measured as units of their own.
      Helpers: (int * int) list
      Params: int
      Private: bool
      /// Never a cleanup candidate: overrides, interface members, attributed or entry points.
      Pinned: bool
      /// A test framework runs it around the tests of its type without naming
      /// it: a constructor, Dispose, InitializeAsync, or setup or teardown.
      Fixture: bool
      Operators: string list
      Operands: string list
      Decisions: string list
      Flow: Flow
      Lloc: int
      Tokens: string list
      /// The body's tokens, signature aside.
      BodyTokens: BodyToken array
      /// The blocks that copy at least two members, each statement in order.
      CopyBlocks: CopyStatement array list
      /// How the code first spells the names body tokens spell otherwise:
      /// VB's, which body tokens spell in lower case.
      Spellings: Map<string, string>
      /// The body as abstraction search reads it, where the language has one.
      Term: Term option
      References: string list
      TestFacts: TestFacts option }

/// What a type check can settle that syntax alone guesses at.
type Fact =
    /// F#: the name in an argument `name = value` names a parameter or property of what is called.
    | NamedArgument
    /// VB: the call takes the argument ByRef.
    | ByRefArgument

/// A file's facts as its project's type check settled them, by the (line,
/// column) of the name or argument each is about. A place it couldn't settle
/// is left to the syntax guess.
type Resolved = Map<Fact, Map<int * int, bool>>

module Resolved =
    let none: Resolved = Map.empty

    /// What the check settled at a place, else the guess.
    let about (fact: Fact) (at: int * int) (guess: unit -> bool) (resolved: Resolved) =
        match resolved.TryFind fact |> Option.bind (Map.tryFind at) with
        | Some settled -> settled
        | None -> guess ()

/// One file as a language adapter reads it.
type ParsedFile =
    { Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      TopDecisions: string list
      TopFlow: Flow
      Units: ParsedUnit list
      Tokens: string list
      Classes: LineClass array
      Ignores: IgnoreMarker list
      Lints: LintFinding list }

type FunctionMetrics =
    { Name: string
      /// The name as code refers to it, without its container.
      SimpleName: string
      Kind: string
      Container: string
      Line: int
      Column: int
      EndLine: int
      EndColumn: int
      Params: int
      Private: bool
      Pinned: bool
      /// A test framework runs it around the tests of its type without naming
      /// it: a constructor, Dispose, InitializeAsync, or setup or teardown.
      Fixture: bool
      Lloc: int
      Cyclomatic: int
      Cognitive: int
      Nesting: int
      Halstead: HalsteadMeasures
      Locs: Locs
      CompressedSize: int
      Maintainability: MaintainabilityIndex option
      FanIn: int option
      FanOut: int option
      Reach: int option
      Tokens: string list
      BodyTokens: BodyToken array
      CopyBlocks: CopyStatement array list
      Spellings: Map<string, string>
      /// The body as abstraction search reads it, where the language has one.
      Term: Term option
      References: string list
      TestFacts: TestFacts option }

type FileMetrics =
    { Path: string
      Language: string
      Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      Loc: Locs
      Functions: FunctionMetrics list
      Halstead: HalsteadMeasures
      Lloc: int
      Cyclomatic: int
      Cognitive: int
      Maintainability: MaintainabilityIndex option
      Entropy: float
      WordCounts: Map<string, int>
      CompressedSize: int
      Redundancy: float option
      EfferentCoupling: int
      AfferentCoupling: int
      Instability: float option
      InstabilityBand: string
      Changes: int option
      Test: bool
      Words: int
      Surprisal: float option
      Ignores: IgnoreMarker list
      Lints: LintFinding list }

type Violation =
    { Rule: string
      Value: float
      Limit: float
      Band: Band }

type QueueEntry =
    { Kind: string
      Name: string
      Path: string
      Line: int
      EndLine: int
      /// Metric name and value, in display order; absent metrics are left out.
      Metrics: (string * float) list
      Changes: int option
      Violations: Violation list
      Severity: Band
      Actions: string list
      Score: float }

type HotspotEntry =
    { Path: string
      Changes: int
      Complexity: int
      Risk: float }

type Commit =
    { Sha: string
      Date: string
      Subject: string
      Delta: float
      Files: string list
      Z: float option }

type UnusualFile =
    { Path: string
      Surprisal: float
      Words: int
      Z: float
      /// Test code, scored against the other test files.
      Test: bool }

/// One-based source coordinates; the end column is just past the last character.
type Place =
    { Path: string
      Name: string
      Line: int
      Column: int
      EndLine: int
      EndColumn: int }

module Place =
    let ofFunction path (fn: FunctionMetrics) =
        ({ Path = path; Name = fn.Name; Line = fn.Line; Column = fn.Column; EndLine = fn.EndLine; EndColumn = fn.EndColumn }: Place)

type Duplicate =
    { Distance: float
      /// Only set when ordered overlap admitted a pair above the distance limit.
      OrderedOverlap: float option
      A: Place
      B: Place }

/// How a language parts statements and writes comments, as pattern text shows code.
type PatternSyntax =
    /// Statements end with ;.
    | Braces
    /// Statements on one line are parted by :.
    | VisualBasic
    /// Statements on one line are parted by ;.
    | FSharp

/// How the bodies of a repeated-body group match, locals renamed in each.
type BodyMatch =
    | Exact
    /// The same fields, some reached through this, Me or a self identifier.
    | QualifiersDiffer
    /// Fields of the containing type renamed too.
    | FieldsRenamed

type RepeatedBody = { Language: string; TokenCount: int; Match: BodyMatch; Definitions: Place list }

/// One body of a parameterized group: the names in its call, type and field
/// slots, each in first-use order.
type BodyInstance = { Definition: Place; Calls: string list; Types: string list; Fields: string list }

/// The slots of a parameterized group whose names differ between bodies.
[<System.Flags>]
type Varying =
    | None = 0
    | Calls = 1
    | Types = 2
    | Fields = 4

type ParameterizedBody =
    { Language: string
      TokenCount: int
      Varies: Varying
      Instances: BodyInstance list }

/// A code shape that recurs across definitions, with ?a, ?b and so on where its
/// uses differ: one method with Arity parameters could replace every use.
type Abstraction =
    { Pattern: string
      /// Syntax nodes in the pattern, holes included.
      Size: int
      Arity: int
      Uses: int
      /// About how many bits of the code extracting it removes.
      Saving: int
      /// The definitions it is used in.
      Sites: Place list
      /// For a statement run, about how many statements its uses step over.
      Gaps: int }

/// Source lines FromLine..ToLine, both included.
type LineRange = { FromLine: int; ToLine: int }

type ClonePartner =
    { Place: Place
      SharedWindows: int
      /// The clone's own lines in the windows it shares with this partner.
      OwnLines: LineRange list
      PartnerLines: LineRange list
      /// Bits a token over the tokens its shared windows cover, as min-entropy filters on.
      Entropy: float }

/// A definition whose body token windows also occur in other definitions.
type Clone =
    { Place: Place
      Language: string
      Density: float
      ClonedWindows: int
      /// Those that hold more than structure, as Clones.carriers reads them.
      TotalWindows: int
      /// Most shared windows first.
      Partners: ClonePartner list }

/// A definition in a clone family, and the lines it shares with the others.
type CloneMember = { Definition: Place; Lines: LineRange list }

/// Clones that copy the same code: partner pairs joined wherever two of them
/// meet at a definition and share enough of the same windows to pair on.
type CloneFamily =
    { Language: string
      /// The lines its members share, summed over them.
      CopiedLines: int
      Pairs: int
      /// Most copied lines first.
      Members: CloneMember list }

/// A test's results over the test runs read.
type TestHistory =
    { Runs: int
      Failures: int
      /// The day of the last failed run, yyyy-MM-dd in UTC.
      LastFailure: string option
      MedianDurationMs: float }

/// One test in the inventory.
type TestCase =
    { Id: string
      Place: Place
      Column: int
      Language: string
      /// xunit, nunit, mstest, expecto or fuchu, from its attributes or the file's imports.
      Framework: string option
      Traits: string list
      Parameterized: bool
      Assertions: string list
      Skip: TestSkip option
      TimeoutMs: int option
      /// SHA-256 of its text, so a verdict on an older version can be told apart.
      SourceHash: string
      Source: string
      /// The production functions it refers to, directly or through test code.
      Refers: Place list
      /// Its results in the test runs read, if any mention it.
      History: TestHistory option }

/// Two tests that read alike: the cosine of their TF-IDF word vectors.
type SimilarTests = { Similarity: float; A: TestCase; B: TestCase }

type TestInventory =
    { Cases: TestCase list
      /// How many test run files were read.
      Runs: int
      Similar: SimilarTests list
      /// Production functions no test reaches, directly or through other code.
      /// Empty when there are no tests.
      Unreached: Place list }

type CleanupEntry = { Path: string; Name: string; Line: int }

type CleanupCandidates =
    { UnusedPrivate: CleanupEntry list
      UnusedPublic: CleanupEntry list }

type Change =
    { Entry: QueueEntry
      BeforeScore: float
      Changed: (string * (float * float)) list }

type SinceBaseline =
    { Fixed: QueueEntry list
      Improved: Change list
      Worse: Change list
      New: QueueEntry list
      Unchanged: int
      NotAnalyzed: QueueEntry list }

type FileError = { Path: string; Error: string }

type Summary =
    { Files: int
      Unreadable: int
      Loc: int
      Sloc: int
      Cloc: int
      Functions: int
      Cyclomatic: int
      Cognitive: int
      AvgCyclomatic: float option
      AvgMaintainability: float option
      AvgInstability: float option
      AvgEntropy: float option
      AvgRedundancy: float option
      Duplicates: int
      /// None when they were not looked for.
      Abstractions: int option
      /// None when they were not looked for.
      SharedRuns: int option
      Clones: int
      CloneFamilies: int
      /// Repeated-body groups by how their bodies match.
      RepeatedBodies: int
      QualifiersDifferBodies: int
      FieldRenamedBodies: int
      ParameterizedBodies: int
      PropertyRuns: int
      Tests: int
      TestFiles: int
      SimilarTests: int
      Lints: int }

type Limits = Map<string, Map<string, float>>

/// How many files each rule left out: the generated-code rules, and the
/// --exclude and config globs.
type LeftOut =
    { Generated: Map<string, int>
      Excluded: Map<string, int> }

/// How far `--semantic` got loading a project before it left the project's files to syntax.
type LoadStage =
    | Restore
    | DesignTimeBuild
    /// A ProjectReference is neither built nor checked with the project.
    | ReferenceResolution
    | TypeCheck

type ProjectFailure = { Project: string; Stage: LoadStage; Reason: string }

/// A place where the type check settled a fact otherwise than syntax guessed.
type Overturned = { Path: string; Line: int; Column: int; Fact: Fact; Settled: bool }

/// What `--semantic` loaded, and how often it disagreed with the guesses.
type SemanticLoad =
    { /// Project files of a language with a checker.
      Projects: int
      Failures: ProjectFailure list
      /// Analyzed files of such a language: those a check covered, and those left to syntax.
      FilesChecked: int
      FilesGuessed: int
      /// Those among FilesGuessed whose check found type errors.
      FilesWithTypeErrors: int
      /// Places the checks settled, and those among them where syntax guessed otherwise.
      Settled: int
      Overturned: Overturned list }

type AnalysisResult =
    { Files: FileMetrics list
      Errors: FileError list
      Edges: (string * string) list
      Summary: Summary
      LeftOut: LeftOut
      Queue: QueueEntry list
      Hotspots: HotspotEntry list
      UnusualChanges: (int * Commit list) option
      UnusualFiles: UnusualFile list
      Duplicates: Duplicate list
      /// Most saving first; None when they were not looked for.
      Abstractions: Abstraction list option
      /// Runs of statements copy candidates share, most saving first; None when
      /// abstractions were not looked for.
      SharedRuns: Abstraction list option
      Clones: Clone list
      /// Most copied lines first.
      CloneFamilies: CloneFamily list
      /// The most tokens repeated first.
      RepeatedBodies: RepeatedBody list
      /// The most tokens repeated first.
      ParameterizedBodies: ParameterizedBody list
      /// The most members first.
      PropertyRuns: (Place * PropertyRun) list
      /// Whether Duplicates and Clones take in test code.
      IncludeTests: bool
      Tests: TestInventory
      Cleanup: CleanupCandidates
      Lints: LintFinding list
      Changes: Map<string, int> option
      Days: int option
      Thresholds: Limits
      SinceBaseline: SinceBaseline option
      /// None without `--semantic`.
      Semantic: SemanticLoad option }

namespace DotnetMetrics

/// The language of a source file. Several extensions can select one language.
[<RequireQualifiedAccess>]
type SourceLanguage =
    | CSharp
    | FSharp
    | VisualBasic

    member language.Id =
        match language with
        | SourceLanguage.CSharp -> "csharp"
        | SourceLanguage.FSharp -> "fsharp"
        | SourceLanguage.VisualBasic -> "vb"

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

/// Source lines FromLine..ToLine, both included.
type LineRange = { FromLine: int; ToLine: int }

/// One-based coordinates in a source file.
[<Struct; RequireQualifiedAccess>]
type SourcePosition = { Line: int; Column: int }

/// Includes Start and stops just before End.
[<Struct; RequireQualifiedAccess>]
type SourceSpan =
    { Start: SourcePosition
      End: SourcePosition }

    member span.Lines = { FromLine = span.Start.Line; ToLine = span.End.Line }

    /// Does other lie within it? A span contains itself.
    member span.Contains (other: SourceSpan) =
        // compare, not <=, which boxes both positions
        compare span.Start other.Start <= 0 && compare other.End span.End <= 0

    member span.StrictlyContains (other: SourceSpan) = span <> other && span.Contains other

/// Zero-based UTF-16 offset and character count for a syntax node.
[<Struct; RequireQualifiedAccess>]
type OffsetSpan = { Offset: int; Length: int }

/// The comment position and the lines it covers for all or selected rules.
type IgnoreMarker =
    { Position: SourcePosition
      Lines: LineRange
      Rules: Set<string> option }

[<RequireQualifiedAccess>]
type LintRule =
    | EmptyCatch
    | RethrowCaught
    | ThrowWithoutInner
    | AsyncVoid
    | GcCollect
    | BlockingWait
    | InterchangeableParameters
    | RepeatedDiscriminator
    | InconsistentBoundary
    | DuplicatePredicate
    | OverlappingLiteralSets
    | PositionalBoolean
    | RedundantResolution
    | DependentOptionals
    | CorrelatedBooleans
    | SentinelValue
    | BoolLiteralComparison
    | CountForAny
    | StringConcatInLoop
    | ListAppendSingle
    | LengthForEmpty
    | TestWithoutAssertion
    | VacuousAssertion
    | EmptyTest
    | SkippedWithoutReason
    | SleepInTest
    | ComplexCondition
    | CommentedOutCode
    | MissingDocstring
    | RedundantIgnore

    member value.Key =
        match value with
        | LintRule.EmptyCatch -> "empty-catch"
        | LintRule.RethrowCaught -> "rethrow-caught"
        | LintRule.ThrowWithoutInner -> "throw-without-inner"
        | LintRule.AsyncVoid -> "async-void"
        | LintRule.GcCollect -> "gc-collect"
        | LintRule.BlockingWait -> "blocking-wait"
        | LintRule.InterchangeableParameters -> "interchangeable-parameters"
        | LintRule.OverlappingLiteralSets -> "overlapping-literal-sets"
        | LintRule.RepeatedDiscriminator -> "repeated-discriminator"
        | LintRule.InconsistentBoundary -> "inconsistent-boundary"
        | LintRule.DuplicatePredicate -> "duplicate-predicate"
        | LintRule.PositionalBoolean -> "positional-boolean"
        | LintRule.RedundantResolution -> "redundant-resolution"
        | LintRule.DependentOptionals -> "dependent-optionals"
        | LintRule.CorrelatedBooleans -> "correlated-booleans"
        | LintRule.SentinelValue -> "sentinel-value"
        | LintRule.BoolLiteralComparison -> "bool-literal-comparison"
        | LintRule.CountForAny -> "count-for-any"
        | LintRule.StringConcatInLoop -> "string-concat-in-loop"
        | LintRule.ListAppendSingle -> "list-append-single"
        | LintRule.LengthForEmpty -> "length-for-empty"
        | LintRule.TestWithoutAssertion -> "test-without-assertion"
        | LintRule.VacuousAssertion -> "vacuous-assertion"
        | LintRule.EmptyTest -> "empty-test"
        | LintRule.SkippedWithoutReason -> "skipped-without-reason"
        | LintRule.SleepInTest -> "sleep-in-test"
        | LintRule.ComplexCondition -> "complex-condition"
        | LintRule.CommentedOutCode -> "commented-out-code"
        | LintRule.MissingDocstring -> "missing-docstring"
        | LintRule.RedundantIgnore -> "redundant-ignore"

[<RequireQualifiedAccess>]
type LintLevel =
    | Off
    | Info
    | Warning
    | Error

    member value.Key =
        match value with
        | LintLevel.Off -> "off"
        | LintLevel.Info -> "info"
        | LintLevel.Warning -> "warning"
        | LintLevel.Error -> "error"

type LintFinding =
    { Path: string
      Position: SourcePosition
      Rule: LintRule
      Message: string
      Level: LintLevel }

    member finding.Line = finding.Position.Line
    member finding.Column = finding.Position.Column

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
      Span: SourceSpan }

/// A test its attributes skip, and the reason they give.
type TestSkip = { Reason: string option }

/// Property tests take generated inputs and their runner checks the returned value.
[<RequireQualifiedAccess>]
type TestKind =
    | Example
    | Parameterized
    | Property

    static member FromParameters count =
        if count > 0 then TestKind.Parameterized else TestKind.Example

    member kind.HasInputs =
        match kind with
        | TestKind.Example -> false
        | TestKind.Parameterized | TestKind.Property -> true

[<RequireQualifiedAccess>]
type TestStatus =
    | Active
    | Pending of TestSkip

    member status.Skip =
        match status with
        | TestStatus.Active -> None
        | TestStatus.Pending skip -> Some skip

/// A runner may prefix a standalone [<Tests>] label with the assembly name.
type RunnerNaming = DeclaredId | MayPrefixAssembly

/// What a language adapter reads off a test: a definition a test attribute
/// marks, or an Expecto or Fuchu test written in a [<Tests>] value.
type TestFacts =
    { /// The fully qualified name test runners give it: namespace, types joined by +, name.
      Id: string
      Attributes: string list
      /// Trait, Category and TestCategory attributes, as name=value.
      Traits: string list
      Kind: TestKind
      Invocations: Invocation list
      Status: TestStatus
      /// The time limit its attributes give as a literal, in milliseconds.
      TimeoutMs: int option
      /// Its body holds no statements.
      Empty: bool
      Naming: RunnerNaming
      /// Its text, attributes and signature included.
      Source: string }

[<AutoOpen>]
module Flags =
    /// Is any of the flags f among x's?
    let inline hasAny (f: 'T when 'T: enum<_>) (x: 'T) = x &&& f <> Unchecked.defaultof<'T>

[<AutoOpen>]
module Tables =
    /// d's value for k, made and kept when there is none.
    let inline getOrAdd (d: System.Collections.Generic.Dictionary<'K, 'V>) (k: 'K) ([<InlineIfLambda>] make: unit -> 'V) =
        match d.TryGetValue k with
        | true, v -> v
        | _ ->
            let v = make ()
            d[k] <- v
            v

    /// k's number, from 0 by first appearance.
    let inline number (ids: System.Collections.Generic.Dictionary<'K, int>) k = getOrAdd ids k (fun () -> ids.Count)

    /// The first position in xs, in order of key, whose key isn't before k.
    let firstNotBefore (keyOf: 'x -> int) (xs: 'x array) k =
        let mutable lo, hi = 0, xs.Length
        while lo < hi do
            let mid = (lo + hi) / 2
            if keyOf xs[mid] < k then lo <- mid + 1 else hi <- mid
        lo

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

/// Where a value that code reads or changes lives. Locals are told apart by
/// their binders, not their names: a lambda's parameter is not the local it shadows.
[<Struct>]
type Ref =
    /// A local the body declares, by where its binder starts in the source.
    | Bound of binderStart: int
    /// A local the body doesn't declare, as a parameter, by its label.
    | Free of local: int
    /// The current instance, by this, Me or a self identifier; for F#, the
    /// module around the code too.
    | This
    /// A name that is no local, as a field, a type or a module, by its label.
    | Outer of name: int

/// How control may leave a statement other than at its end, or come into it
/// other than from the one before.
[<System.Flags>]
type Exits =
    | None = 0uy
    /// By return, break, continue, goto, yield or Exit, or by being the last
    /// of an F# chain, whose value it gives.
    | Leaves = 1uy
    /// By throw, or VB's Stop or End.
    | Throws = 2uy
    /// By a bare throw outside the catch it rethrows from. It Throws too, out of that catch as well.
    | Rethrows = 4uy
    /// By an exception, from code the tool can't see or a check of the language's.
    | MayThrow = 8uy
    /// A goto may enter it at its label.
    | Entered = 16uy

/// What code does to a place.
type Access =
    /// It names it, to read it or write it.
    | Reads = 0uy
    /// It binds a local, which statements after it may use.
    | Declares = 1uy
    /// It assigns, increments, deconstructs into or passes by reference a local.
    | Rebinds = 2uy
    /// It may change the object a place holds: it assigns a member or an
    /// element of it, calls a method on it, or passes it to a method of this's
    /// or a delegate.
    | Mutates = 3uy

/// What the code of a node does to a place.
[<Struct>]
type Touch = { Node: int; Access: Access; Ref: Ref }

/// What a statement does, its lambdas' code included but not their exits.
type Effects =
    { Reads: Ref array
      Declares: Ref array
      Rebinds: Ref array
      Mutates: Ref array
      Exits: Exits }

/// Code a front end can't see through, taken to read and change nothing it
/// isn't told of and never to throw, until compiler facts say better. The one
/// list of what is assumed so: each front end maps its syntax kinds to these.
type Assumption =
    /// Reading a member, an element, or the parts a pattern takes apart: a
    /// getter, an indexer, an active pattern or a Deconstruct may be user code.
    | Getter
    /// Assigning a member or an element: a setter, an indexer or an event's
    /// add may be user code. The assignment mutates what it reaches anyway,
    /// so this only means it adds no exit.
    | Setter
    /// An operator, compound assignment or increment, which may be overloaded.
    | Operator
    /// A cast, or the ToString an interpolation calls, which may be user code.
    | Conversion

/// What a node's own code does, apart from its children's.
type Conduct =
    /// It runs code the tool can't see, as a call, a creation or an await:
    /// it may change whatever its operands reach, and throw. What a front end
    /// doesn't recognise is taken to do this.
    | Unseen
    /// It runs no code: it groups, declares, names, jumps or spells a value,
    /// and its front end tells what it does.
    | Plain
    /// It runs code taken to do no more than its front end tells.
    | Assumed of Assumption
    /// It only names what it holds, as nameof does: code around it doesn't reach them.
    | Naming

module Ref =
    /// May a and b be one place? This and an Outer may: a field is part of its instance.
    let overlaps a b =
        a = b
        || match a, b with
           | This, Outer _
           | Outer _, This -> true
           | _ -> false

module Effects =
    let none = { Reads = [||]; Declares = [||]; Rebinds = [||]; Mutates = [||]; Exits = Exits.None }

    /// The places e declares, rebinds or mutates.
    let changes (e: Effects) = Array.concat [ e.Declares; e.Rebinds; e.Mutates ]

    /// Does e rebind or mutate a place?
    let writes (e: Effects) = e.Rebinds.Length > 0 || e.Mutates.Length > 0

    /// Can a statement doing a trade places with one doing b, leaving what
    /// each reads unchanged? Not if either changes what the other touches; nor
    /// if either may exit while the other may too, since their order picks the
    /// exit, or while the other writes, which the exit would skip or let
    /// happen; nor if a goto may enter either.
    ///
    /// Assumed, beside each Assumption: two names never hold one object, a ref
    /// local and what it refers to included, nor name one static member through
    /// types the file doesn't declare, a type derived from its own or a
    /// property named like its type; and unseen code reaches only what it is handed, its
    /// own instance, and what the body's lambdas and local functions use, not
    /// what an object it is handed was given before, nor what an F# function
    /// it is handed was, if applying another one made it. Nor is a parameter or
    /// local handed on taken for a function, unless the body shows that it is one.
    let commutes (a: Effects) (b: Effects) =
        let mayExit e = e.Exits <> Exits.None
        let apart (changed: Ref array) (used: Ref array) =
            not (changed |> Array.exists (fun r -> used |> Array.exists (Ref.overlaps r)))
        let entered e = hasAny Exits.Entered e.Exits
        not (entered a || entered b)
        && not (mayExit a && (mayExit b || writes b))
        && not (mayExit b && writes a)
        && apart (changes a) (changes b)
        && apart (changes a) b.Reads
        && apart (changes b) a.Reads

/// Where a node's code is written again in the source, by spans.
[<Struct>]
type Echo = { Original: OffsetSpan; Copy: OffsetSpan }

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
      Echoes: Echo array
      /// What each node's own code does, in order of node: of its
      /// locals alone, by name, in VB so far.
      Touches: Touch array
      /// The nodes, in order, whose own code is Unseen, and what they do
      /// beside their Touches: whatever code the body leaves to run later does.
      Unseen: int array
      LaterTouches: struct (Access * Ref) array
      /// How each node's code may leave, its lambdas' aside.
      Exits: Exits array }

    member term.OffsetSpanAt node =
        { OffsetSpan.Offset = term.Starts[node]; OffsetSpan.Length = term.Lengths[node] }

/// What a body token names, as the field and parameterized comparisons read it. A self
/// qualifier is the this, Me or self before a field, followed by the dot. A
/// comparison is a VB = that assigns nothing, and Self an F# self identifier
/// anywhere else. A local's name outside that local's scope is Other.
type BodyRole =
    | Other = 0uy
    | Local = 1uy
    | Field = 2uy
    | SelfQualifier = 3uy
    | Comparison = 4uy
    | Self = 5uy
    /// The method a call invokes.
    | Call = 6uy
    | TypeName = 7uy

/// Clone windows number locals and ignore runs made up entirely of
/// structure and locals, except calls and indexing through a local.
[<RequireQualifiedAccess>]
type WindowKind =
    | Content = 0uy
    | Structure = 1uy
    | Local = 2uy

/// A window uses name spelling to recognize locals. Role records the
/// binding at this occurrence for field and parameterized comparisons.
[<Struct>]
type BodyToken =
    { Line: int
      Text: string
      Window: WindowKind
      Role: BodyRole }

    member token.IsWindowLocal =
        match token.Window with
        | WindowKind.Local -> true
        | WindowKind.Structure | WindowKind.Content -> false
        | _ -> invalidArg "token" "Unknown clone window token kind"

    member token.IsContent =
        match token.Window with
        | WindowKind.Content -> true
        | WindowKind.Local | WindowKind.Structure -> false
        | _ -> invalidArg "token" "Unknown clone window token kind"

/// What a language adapter found, before and after measurement.
[<RequireQualifiedAccess>]
type DefinitionKind =
    | Method
    | Constructor
    | Finalizer
    | Operator
    | LocalFunction
    | Property
    | Indexer
    | Event
    | Member
    | Function
    | Value
    | Test

    member kind.Label =
        match kind with
        | DefinitionKind.Method -> "method"
        | DefinitionKind.Constructor -> "constructor"
        | DefinitionKind.Finalizer -> "finalizer"
        | DefinitionKind.Operator -> "operator"
        | DefinitionKind.LocalFunction -> "local-function"
        | DefinitionKind.Property -> "property"
        | DefinitionKind.Indexer -> "indexer"
        | DefinitionKind.Event -> "event"
        | DefinitionKind.Member -> "member"
        | DefinitionKind.Function -> "function"
        | DefinitionKind.Value -> "value"
        | DefinitionKind.Test -> "test"

/// One definition as a language adapter reads it.
type ParsedUnit =
    { Name: string
      Kind: DefinitionKind
      Container: string
      /// The type whose fields its body reads: its namespace, the types around it
      /// and how many type parameters each takes.
      FieldOwner: string
      FieldReads: SourcePosition list
      /// The types that declare each field its body names, where a type check settled it.
      FieldsDeclaredIn: Map<string, Set<string>>
      Span: SourceSpan
      /// Line ranges of named helpers inside it, measured as units of their own.
      Helpers: LineRange list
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
      /// Its body is one call and nothing else: returned, awaited or a
      /// statement, through a path of names joined by . or ?. The arguments are
      /// names, member reads, literals, strings without holes, null, default,
      /// typeof, sizeof, nameof, AddressOf, tuples of these, named, ref or
      /// out. Casts, checked and type arguments don't matter; a second call,
      /// new, an operator, index, branch, lambda or an awaited argument does.
      Forwards: bool
      /// How the code first spells the names body tokens spell otherwise:
      /// VB's, which body tokens spell in lower case.
      Spellings: Map<string, string>
      /// The body as abstraction search reads it, where the language has one.
      Term: Term option
      References: string list
      TestFacts: TestFacts option }

    member x.Line = x.Span.Start.Line
    member x.Column = x.Span.Start.Column
    member x.EndLine = x.Span.End.Line
    member x.EndColumn = x.Span.End.Column

/// What a type check can settle that syntax alone guesses at.
type Fact =
    /// F#: the name in an argument `name = value` names a parameter or property of what is called.
    | NamedArgument
    /// VB: the call takes the argument ByRef.
    | ByRefArgument
    /// C#: the name reads a field or property of the type around it, inherited ones too.
    | OwnData

/// A data read always has a declaring type. Shared files can have more
/// than one when their projects supply different parts of a partial type.
[<RequireQualifiedAccess>]
type Resolution =
    | Named of bool
    | ByRef of bool
    | DataRead of declaringType: string * otherTypes: Set<string>
    | NotData

    member answer.Fact =
        match answer with
        | Resolution.Named _ -> NamedArgument
        | Resolution.ByRef _ -> ByRefArgument
        | Resolution.DataRead _
        | Resolution.NotData -> OwnData

    member answer.Holds =
        match answer with
        | Resolution.Named holds
        | Resolution.ByRef holds -> holds
        | Resolution.DataRead _ -> true
        | Resolution.NotData -> false

    member answer.DeclaringTypes =
        match answer with
        | Resolution.DataRead (owner, others) -> Some (others.Add owner)
        | Resolution.Named _
        | Resolution.ByRef _
        | Resolution.NotData -> None

/// Absence at a position leaves the decision to syntax.
type Resolved = Map<SourcePosition, Resolution>

module Resolved =
    let none: Resolved = Map.empty

    let about fact at guess (resolved: Resolved) =
        match resolved.TryFind at with
        | Some answer when answer.Fact = fact -> answer.Holds
        | Some _ | None -> guess ()

[<RequireQualifiedAccess>]
type LiteralValue =
    | Text of string
    | Character of char
    | Integer of int

[<RequireQualifiedAccess>]
type BoundaryOperand =
    | Path of string list
    | Number of int

type Strictness = Strict | Inclusive

[<RequireQualifiedAccess>]
type CaseLabel =
    | Name of string list
    | Text of string

[<RequireQualifiedAccess>]
type FlagReceiver =
    | EnclosingType of string
    | Named of string list

[<RequireQualifiedAccess>]
type OptionalSite =
    | Presence of FlagReceiver
    | Initialization of typeName: string option

type ResolutionUse = StoredClassification | ClassifierCall

/// Syntax facts awaiting comparison within or across functions, discarded after linking.
[<RequireQualifiedAccess>]
type LintEvidence =
    | Resolution of receiver: string list * classification: string * ResolutionUse
    | Boundary of lower: BoundaryOperand * upper: BoundaryOperand * Strictness * showsLimit: bool
    | Discriminator of Set<CaseLabel>
    | OptionalPair of OptionalSite * string * string
    | BooleanPair of FlagReceiver * string * string
    | Sentinel of subject: string list * fallback: LiteralValue
    | Predicate of tokens: string
    | LiteralSet of Set<LiteralValue>

/// One file as a language adapter reads it.
type ParsedFile =
    { Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      TopDecisions: string list
      TopFlow: Flow
      Units: ParsedUnit list
      /// F# values that hold code: compared for copies, measured nowhere else.
      Values: ParsedUnit list
      Tokens: string list
      Classes: LineClass array
      Ignores: IgnoreMarker list
      Evidence: (SourcePosition * LintEvidence) list
      Lints: LintFinding list }

/// A function's place in the call graph, as Calls counts it.
type CallCounts = { FanIn: int; FanOut: int; Reach: int }

type FunctionMetrics =
    { Name: string
      /// The name as code refers to it, without its container.
      SimpleName: string
      Kind: DefinitionKind
      Container: string
      FieldOwner: string
      /// The types that declare each field its body names, where a type check settled it.
      FieldsDeclaredIn: Map<string, Set<string>>
      Span: SourceSpan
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
      /// None for test code and F# values, which the call graph leaves out, and before CallGraph.annotate.
      CallCounts: CallCounts option
      Tokens: string list
      BodyTokens: BodyToken array
      /// As ParsedUnit's.
      Forwards: bool
      Spellings: Map<string, string>
      /// The body as abstraction search reads it, where the language has one.
      Term: Term option
      References: string list
      TestFacts: TestFacts option }

    member x.Line = x.Span.Start.Line
    member x.Column = x.Span.Start.Column
    member x.EndLine = x.Span.End.Line
    member x.EndColumn = x.Span.End.Column

/// Facts that require the project, its configuration or its history.
type FileContext =
    { Coupling: Coupling.Counts
      Test: bool
      Changes: int option
      Surprisal: float option }

/// Single-file analysis has no project context. Linking supplies it once.
type FileData<'context> =
    { Path: string
      Language: SourceLanguage
      Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      Loc: Locs
      Functions: FunctionMetrics list
      /// F# values that hold code: compared for copies, counted nowhere else.
      Values: FunctionMetrics list
      Halstead: HalsteadMeasures
      Lloc: int
      Cyclomatic: int
      Cognitive: int
      Maintainability: MaintainabilityIndex option
      Entropy: float
      WordCounts: Map<string, int>
      CompressedSize: int
      Redundancy: float option
      Words: int
      Ignores: IgnoreMarker list
      Lints: LintFinding list
      Context: 'context }

type MeasuredFile = FileData<(SourcePosition * LintEvidence) list>
type FileMetrics = FileData<FileContext>

/// Only these function metrics have thresholds and suggested actions.
[<RequireQualifiedAccess>]
type FunctionRule =
    | Cyclomatic
    | Cognitive
    | Nesting
    | Lines
    | Params
    | Maintainability

    member rule.Key =
        match rule with
        | FunctionRule.Cyclomatic -> "cyclomatic"
        | FunctionRule.Cognitive -> "cognitive"
        | FunctionRule.Nesting -> "nesting"
        | FunctionRule.Lines -> "lines"
        | FunctionRule.Params -> "params"
        | FunctionRule.Maintainability -> "maintainability"

    static member All =
        [ FunctionRule.Cyclomatic; FunctionRule.Cognitive; FunctionRule.Nesting
          FunctionRule.Lines; FunctionRule.Params; FunctionRule.Maintainability ]

[<RequireQualifiedAccess>]
type QueueRule =
    | Function of FunctionRule
    | Hotspot
    | FileLines
    | Efferent

    member rule.Key =
        match rule with
        | QueueRule.Function metric -> metric.Key
        | QueueRule.Hotspot -> "hotspot"
        | QueueRule.FileLines -> "file-lines"
        | QueueRule.Efferent -> "efferent"

/// Call graph figures appear in the report without breaking a rule.
[<RequireQualifiedAccess>]
type QueueMetric =
    | Checked of FunctionRule
    | FanIn
    | FanOut
    | Reach
    | UnknownBaselineMetric of string

    member metric.Key =
        match metric with
        | QueueMetric.Checked rule -> rule.Key
        | QueueMetric.FanIn -> "fan-in"
        | QueueMetric.FanOut -> "fan-out"
        | QueueMetric.Reach -> "reach"
        | QueueMetric.UnknownBaselineMetric key -> key

type Violation =
    { Rule: QueueRule
      Value: float
      Limit: float
      Band: Band }

/// Only an imported baseline can contain a kind this version doesn't emit.
[<RequireQualifiedAccess>]
type QueueKind =
    | File
    | Definition of DefinitionKind
    | UnknownBaselineKind of string

    member kind.Label =
        match kind with
        | QueueKind.File -> "file"
        | QueueKind.Definition definition -> definition.Label
        | QueueKind.UnknownBaselineKind label -> label

type QueueEntry =
    { Kind: QueueKind
      Name: string
      Path: string
      Lines: LineRange
      /// Metric name and value, in display order; absent metrics are left out.
      Metrics: (QueueMetric * float) list
      Changes: int option
      Violations: Violation list
      Severity: Band
      Actions: string list
      Score: float }

    member entry.Line = entry.Lines.FromLine
    member entry.EndLine = entry.Lines.ToLine

type HotspotEntry =
    { Path: string
      Changes: int
      Complexity: int
      Risk: float }

/// How many commits touched each file in the last Days days.
type Churn = { Days: int; Counts: Map<string, int> }

type Commit =
    { Sha: string
      Date: string
      Subject: string
      Delta: float
      Files: string list }

/// A commit and its z-score against the commits before it.
type UnusualChange = { Commit: Commit; Z: float }

type UnusualChanges =
    { /// How many commits were looked at.
      Examined: int
      /// Most unusual first.
      Unusual: UnusualChange list }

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
      Span: SourceSpan }

    member x.Line = x.Span.Start.Line
    member x.Column = x.Span.Start.Column
    member x.EndLine = x.Span.End.Line
    member x.EndColumn = x.Span.End.Column

module Place =
    let ofFunction path (fn: FunctionMetrics) =
        ({ Path = path; Name = fn.Name; Span = fn.Span }: Place)

    /// Does one lie within the other, in the same file? Two of the same span do.
    let nested (a: Place) (b: Place) =
        a.Path = b.Path && (a.Span.Contains b.Span || b.Span.Contains a.Span)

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

type RepeatedBody = { Language: SourceLanguage; TokenCount: int; Match: BodyMatch; Definitions: Place list }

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
    { Language: SourceLanguage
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
      Sites: Place list }

type ClonePartner =
    { Place: Place
      SharedWindows: int
      /// The clone's own lines in the windows it shares with this partner.
      OwnLines: LineRange list
      PartnerLines: LineRange list
      /// Bits a token over the tokens the shared windows cover, in the one of the
      /// two where they carry most, as min-entropy filters on.
      Entropy: float }

/// A definition whose body token windows also occur in other definitions.
type Clone =
    { Place: Place
      Language: SourceLanguage
      Density: float
      ClonedWindows: int
      /// Those that hold more than structure, as Clones.carriers reads them.
      TotalWindows: int
      /// Most shared windows first.
      Partners: ClonePartner list }

/// A definition in a clone family, and the lines it shares with the others.
type CloneMember = { Definition: Place; Lines: LineRange list }

/// Code that every copy of one body shares with every copy of another, so
/// many partner pairs in one: each of Definitions with each of Others, or
/// with each other when Others is empty. One that contains another is not its partner.
type CloneMatch =
    { SharedWindows: int
      Entropy: float
      Definitions: CloneMember list
      Others: CloneMember list }

/// Clones that copy the same code: partner pairs joined wherever two of them
/// meet at a definition and share enough of the same windows to pair on.
type CloneFamily =
    { Language: SourceLanguage
      /// The lines its members share, summed over them.
      CopiedLines: int
      Pairs: int
      /// Most copied lines first.
      Members: CloneMember list }

/// One test after folding all its data rows in one run.
type TestRun = { DurationMs: float; FailedOn: System.DateOnly option }

/// Derive the failure count and latest UTC day from the same runs.
type TestHistory =
    private
        { RunCount: int
          FailureCount: int
          Latest: System.DateOnly option
          MedianMs: float }

    member h.Runs = h.RunCount
    member h.Failures = h.FailureCount
    member h.LastFailure = h.Latest |> Option.map (fun d -> d.ToString ("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture))
    member h.MedianDurationMs = h.MedianMs

    static member OfRuns (runs: TestRun list) =
        match runs with
        | [] -> None
        | _ ->
            let sorted = runs |> List.map _.DurationMs |> List.sort |> Array.ofList
            let n = sorted.Length
            let failures = runs |> List.choose _.FailedOn
            Some
                { RunCount = n
                  FailureCount = failures.Length
                  Latest = failures |> List.sortDescending |> List.tryHead
                  MedianMs = if n % 2 = 1 then sorted[n / 2] else (sorted[n / 2 - 1] + sorted[n / 2]) / 2.0 }

/// One test in the inventory.
type TestCase =
    { Id: string
      Place: Place
      Language: SourceLanguage
      /// xunit, nunit, mstest, expecto or fuchu, from its attributes or the file's imports.
      Framework: string option
      Traits: string list
      Kind: TestKind
      Assertions: string list
      Status: TestStatus
      TimeoutMs: int option
      /// SHA-256 of its text, so a verdict on an older version can be told apart.
      SourceHash: string
      Source: string
      /// The production functions it refers to, directly or through test code.
      Refers: Place list
      /// Its results in the test runs read, if any mention it.
      History: TestHistory option }

    member test.Column = test.Place.Column
    member test.Parameterized = test.Kind.HasInputs
    member test.Skip = test.Status.Skip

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

type MetricChange = { Metric: QueueMetric; Before: float; After: float }

type Change =
    { Entry: QueueEntry
      BeforeScore: float
      Changed: MetricChange list }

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
      Tests: int
      TestFiles: int
      SimilarTests: int
      Lints: int }

/// Configuration can override any subset of the named thresholds.
type ThresholdOverrides = Map<string, Map<string, float>>

type RuleLimits = { Warning: float; Critical: float }

/// Fully populated analysis settings. Counts retain their numeric precision
/// for report output and are converted to integers by the consuming algorithm.
type Limits =
    { Rules: Map<QueueRule, RuleLimits>
      MinChanges: float
      ChangesFloor: float
      ComplexityFloor: float
      UnusualZ: float
      MaxDistance: float
      MinTokenOverlap: float
      MinOrderedOverlap: float
      DuplicateTokens: float
      FSharpDuplicateTokens: float
      WindowTokens: float
      MinDensity: float
      MinSharedWindows: float
      MinSharedWindowsVB: float
      MinSharedWindowsFSharp: float
      MinEntropy: float
      MinSize: float
      MaxArity: float
      MinUses: float
      MaxResults: float
      RepeatedTokens: float
      ParameterizedTokens: float
      MinSimilarity: float
      MaxNeighbours: float }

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
    /// A source generator failed, so files that need its code have type errors; the rest is checked.
    | SourceGeneration

    /// Whether a failure at this stage counts its project as not type-checked.
    member stage.StopsCheck =
        match stage with
        | Restore | DesignTimeBuild | ReferenceResolution | TypeCheck -> true
        | SourceGeneration -> false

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
      UnusualChanges: UnusualChanges option
      UnusualFiles: UnusualFile list
      Duplicates: Duplicate list
      /// Most saving first; None when they were not looked for.
      Abstractions: Abstraction list option
      /// Runs of statements copy candidates share, most saving first; None when
      /// abstractions were not looked for.
      SharedRuns: Abstraction list option
      Clones: Clone list
      /// The clones' partner pairs, most shared windows first.
      CloneMatches: CloneMatch list
      /// Most copied lines first.
      CloneFamilies: CloneFamily list
      /// The most tokens repeated first.
      RepeatedBodies: RepeatedBody list
      /// Longest bodies first, then most copies.
      ParameterizedBodies: ParameterizedBody list
      /// Whether Duplicates and Clones take in test code.
      IncludeTests: bool
      Tests: TestInventory
      Cleanup: CleanupCandidates
      Lints: LintFinding list
      /// None when the changes were not read from git.
      Churn: Churn option
      Thresholds: Limits
      SinceBaseline: SinceBaseline option
      /// None without `--semantic`.
      Semantic: SemanticLoad option }

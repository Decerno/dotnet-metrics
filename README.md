# dotnet-metrics

A code metrics tool for C#, F# and Visual Basic, written in F#. It is a port of
[jolt-metrics](https://github.com/jlt-commons/jolt-metrics), which does the same
for Clojure and Scheme. It computes cyclomatic and cognitive complexity,
Halstead metrics, the maintainability index and coupling. It also finds unusual
commits, files whose vocabulary doesn't fit the project, and near-copies of
methods. The report opens with a ranked refactoring queue: what to clean up
first, and why.

## Metrics

| Metric | Source | What it measures |
|---|---|---|
| LOC / SLOC / CLOC | `Loc` | total, source and comment lines |
| Cyclomatic complexity | `Cyclomatic` | independent paths |
| Cognitive complexity | `Cognitive` | how hard the control flow is to read |
| Halstead metrics | `Halstead` | vocabulary, length, volume, difficulty, effort, time, bugs |
| Maintainability index | `Maintainability` | composite: Halstead volume + cyclomatic + LOC |
| Nesting depth | `Cognitive` | how deeply control structures nest |
| Coupling / instability | `Coupling` | afferent/efferent coupling between files, by the types and modules they name |
| Fan-in / fan-out / reach | `Calls`, `CallGraph` | per method: how many refer to it, how many it refers to, how many depend on it at any distance |
| Hotspot risk | `Hotspot` | how complex a file is and how often it changes |
| Unusual changes | `Entropy`, `Git` | commits that changed the code's information content far more than usual |
| Entropy / surprisal | `Entropy` | a file's word entropy, and how unexpected its words are given the rest of the project; test files, with `--include-tests`, given the other test files |
| Compressed size / redundancy | `Compression` | an upper bound on a method's or file's Kolmogorov complexity, and how much of a file is repetition |
| Repeated bodies | `RepeatedBodies` | whole bodies repeated after renaming locals, with a second comparison that also renames declared fields |
| Parameterized bodies | `RepeatedBodies` | whole bodies that share a structure while the methods they call or the types they name vary |
| Near-duplicates | `Compression`, `MinHash`, `TokenIndex` | pairs of methods whose normalized compression distance says one is nearly a copy of the other, or, when asked, that share most of their tokens in the same order |
| Abstraction opportunities | `Abstractions`, the adapters | code shapes that recur across methods with different arguments, often enough for one method to replace them: the pattern, with its parameters as holes, its uses, and how many bits of the code extracting it saves |
| Shared statement runs | `Abstractions`, the adapters | consecutive statements that could form a shared method, found in clones, near-duplicates and repeated bodies |
| Cloned code | `Clones` | methods whose 20-token body windows, locals renumbered in each, recur in other methods of the same language: the share copied, and which lines on both sides, grouped into families of methods that copy the same code |
| Test inventory | `Inventory`, the adapters | every test with its runner name, framework, traits, assertions and source hash |
| Similar tests | `TestSimilarity` | pairs of tests whose names, assertions and text read alike |
| Test links | `CallGraph` | the production functions each test refers to, and those no test reaches |
| Lint findings | `Lint`, the adapters | likely bugs and needless work in C#, F# and VB |
| Since the baseline | `Baseline` | what a refactor changed: the queue entries fixed, improved, made worse or added since an earlier run |

## Usage

```console
dotnet run --project src/DotnetMetrics -- src                 # print the Markdown report
dotnet run --project src/DotnetMetrics -- src report.html     # one page to share
dotnet run --project src/DotnetMetrics -- src --format json   # for tools, LLMs and --baseline
dotnet run --project src/DotnetMetrics -- src --format sarif  # for code scanning
```

Install it from NuGet as a .NET tool:

```console
dotnet tool install --global Decerno.DotnetMetrics
dotnet-metrics src report.html
```

Or pack and install it from source:

```console
dotnet pack src/DotnetMetrics -c Release
dotnet tool install --global --add-source src/DotnetMetrics/bin/Release Decerno.DotnetMetrics
```

Churn, hotspots and unusual changes need `git` on the PATH.

### Options

| Option | Default | Meaning |
|---|---|---|
| `--format md\|json\|html\|sarif` | from the output file, else `md` | Markdown for reading, JSON for tools, HTML to share, SARIF for code scanning |
| `--top N` | 25 | queue entries to show in Markdown and HTML |
| `--days N` | 90 | how much git history counts as recent churn |
| `--commits N` | 500 | how many recent commits to check for unusual changes |
| `--no-git` | | skip git history, so no churn, hotspots or unusual changes |
| `--no-gitignore` | | analyze files git ignores too |
| `--no-abstractions` | | skip the search for abstraction opportunities and shared statement runs |
| `--semantic` | `semantic` in the config, else off | restore and type-check the projects, and read named and ByRef arguments and a C# type's fields from the types (below) |
| `--include-generated` | off | analyze generated files too, which are otherwise skipped (below) |
| `--include-tests` | `includeTests` in the config, else off | take test code into repeated bodies, near-duplicates, clones, abstractions and unusual files, test files scored against each other; test code is marked `(test)`, and `"test": true` in JSON. `--duplicates-in-tests` and `duplicatesInTests` are its old names |
| `--exclude GLOB` | | leave out matching files, relative to the directory; can be repeated |
| `--config FILE` | `<dir>/.dotnet-metrics.json` | the config file |
| `--baseline FILE` | | an earlier `--format json` report; the report then opens with what the queue gained and lost since |
| `--trx DIR` | `trxFolder` in the config | test run results (`.trx`, from `dotnet test --logger trx`) under DIR, read for each test's runs and failures |

To check a refactor, save the report before it and compare after:

```console
dotnet-metrics src before.json
dotnet-metrics src --baseline before.json
```

The command exits 2 on bad usage, a bad config or a missing directory, and 1
when it can't write the output file. A file
that doesn't parse doesn't fail the run; the report lists it under
`Files not analyzed`. F# that the compiler accepts only behind a flag still
parses: FSharp.Core's inline IL and library-only constructs, and indentation
that `--strict-indentation-` allows. Generated code is skipped: files with an
`<auto-generated>` marker in the comments before their first line of code,
`*.g.cs`/`.vb`, `*.g.i.cs`/`.vb`, `*.Designer.cs`/`.vb`, `*.generated.cs`/`.vb`,
`TemporaryGeneratedFile_*.cs`, anything under the upgrade wizard's
`MigrationBackup/` and `_UpgradeReport_Files/`, and EF Core migrations: a C#
class deriving from `Migration` that overrides `Up(MigrationBuilder ...)`, or a
VB one that `Inherits Migration` and `Overrides Sub Up`. EF writes no header on
those, only on their `.Designer` files and the model snapshot. File names match
whatever their case. The summary says how many files each of these rules, and each
`--exclude` or config `exclude` glob, left out; `--include-generated` turns these rules off. `bin/`, `obj/`, `packages/`, `node_modules/` and
hidden directories are skipped without a count. The same directory rules apply to Git history when identifying unusual changes.

### Configuration

Put project settings in `.dotnet-metrics.json` in the analyzed directory.
Comments and trailing commas are allowed:

```json
{
  "exclude": ["vendor/**", "**/Migrations/**"],
  "testPaths": ["test", "tests", "**/*.Tests"],
  "apiNamespaces": ["My.Lib", "My.Lib.Api.*"],
  "apiPaths": ["src/My.Lib/Public"],
  "thresholds": {
    "cyclomatic": { "warning": 8, "critical": 15 },
    "duplicates": { "max-distance": 0.3 }
  },
  "linters": { "missing-docstring": "warning", "empty-catch": "off" },
  "assertionPatterns": ["*Assert.*", "*.Should*", "Check.*"],
  "extraTestAttributes": ["SkippableFact"],
  "trxFolder": "TestResults",
  "includeTests": false,
  "semantic": false
}
```

Every problem in a config is reported at once, and a bad config stops the run.
The globs and the threshold keys work as in jolt-metrics; `[A-Z]` and `[!A-Z]`
match one character. Test code is measured but never queued, never called
unused, and left out of repeated bodies, near-duplicates, clones, abstractions
and unusual files unless `includeTests` or `--include-tests` takes it in. Test code is every
file under a test project or a test path. A test project is a folder holding a
`.csproj`, `.fsproj` or `.vbproj` that sets `<IsTestProject>true</IsTestProject>`,
builds on `MSTest.Sdk`, or references `Microsoft.NET.Test.Sdk`, `xunit`,
`xunit.v3`, `NUnit`, `MSTest` or `MSTest.TestFramework` (an old-style project:
`nunit.framework`, `xunit.core` or the Visual Studio unit test framework).
`<IsTestProject>false</IsTestProject>` says it isn't. Project files are read as
XML, not evaluated. The default test paths are directories at any depth named
`test` or `tests`, ending in `Test` or `Tests` (`Tests`, `My.Lib.Tests`,
`ApiIntegrationTest`), or starting with `Test` and a capital letter
(`TestShopAPI`, and also `TestData` or `TestUtilities`, but not `Testing` or
`Testimonials`): `["test", "tests", "**/*Test", "**/*Tests", "**/Test[A-Z]*/**"]`.
A `testPaths` list replaces these defaults; test projects are found either way.

The defaults go by folder name only, so they also catch production code in a
folder that happens to be named like a test: `LoadTest`, `AbTest`, `SpeedTest`
or `TestHarness` all match. Everything in such a folder counts as test code,
so it's never queued, never called unused, and left out of repeated bodies,
near-duplicates, clones, abstractions and unusual files. If a report seems to be missing a
folder, check whether its name matches. To fix it, list your own test paths,
which replace the defaults (test projects are still found from their project
files):

```json
{ "testPaths": ["test", "tests", "**/*.Tests", "**/*.IntegrationTests"] }
```

Methods with `[Fact]`, `[Theory]`, `[Test]`, `[TestMethod]`, `[Property]` and
the like are tests wherever they are.

#### Thresholds

| Key | Default |
|---|---|
| `cyclomatic` | `{ "warning": 10, "critical": 20 }` |
| `cognitive` | `{ "warning": 15, "critical": 25 }` |
| `nesting` | `{ "warning": 3, "critical": 5 }` |
| `lines` | `{ "warning": 20, "critical": 50 }` |
| `params` | `{ "warning": 4, "critical": 7 }` |
| `maintainability` | `{ "warning": 38.0, "critical": 10.0 }` (lower is worse) |
| `file-lines` | `{ "warning": 500, "critical": 1000 }` |
| `efferent` | `{ "warning": 19, "critical": 39 }` |
| `hotspot` | `{ "warning": 0.5, "critical": 0.8, "min-changes": 3, "changes-floor": 20, "complexity-floor": 100 }` |
| `unusual` | `{ "z": 3.0 }` |
| `duplicates` | `{ "max-distance": 0.35, "min-token-overlap": 0, "min-ordered-overlap": 0, "min-tokens": 40, "min-tokens-fsharp": 30 }` |
| `abstractions` | `{ "min-size": 8, "max-arity": 4, "min-uses": 2, "max-results": 50 }` |
| `clones` | `{ "window-tokens": 20, "min-density": 0.2, "min-shared-windows": 6, "min-shared-windows-vb": 5, "min-shared-windows-fsharp": 3, "min-entropy": 2.5 }` |
| `repeated-bodies` | `{ "min-tokens": 0 }` |
| `parameterized-bodies` | `{ "min-tokens": 20 }` |
| `similar-tests` | `{ "min-similarity": 0.6, "max-neighbours": 10 }` |

`duplicates` compares definitions of at least `min-tokens` tokens in C# and VB
and `min-tokens-fsharp` in F#, which says the same in fewer tokens: the
editing-scenario function takes 51 tokens in C#, 42 in VB and 38 in F#. A config
that sets only `min-tokens` gets three quarters of it for F#.

Pairs to compare come from MinHash over runs of three tokens, so a copy whose
statements were reordered can be missed. A `min-token-overlap` above 0 also
compares definitions of one language that share at least that share of the
longer one's tokens in any order, found with a SourcererCC-style token index;
a token four times on one side and twice on the other counts twice. Their
compression distance still has to be under `max-distance`, unless
`min-ordered-overlap` is above 0 too: then a pair the index proposes is also
listed when that share of the longer one's tokens match in the same order,
gaps allowed (their longest common subsequence). The Ordered column, and
`ordered_overlap` in JSON, added in schema version 3, gives that share for the
pairs it let in, and is empty or null for the rest; `min-ordered-overlap`
needs `min-token-overlap`.
On nopCommerce, 70% and 80% add 541 pairs to 10,210, nearly all boilerplate:
constructors, table mappings, validators and list-model factories, copies too
edited for compression to call them close. Both are off by default; a low
`min-token-overlap` can be slow on repetitive code.

`abstractions` looks for patterns of at least `min-size` syntax nodes that take
at most `max-arity` parameters and are used at least `min-uses` times; set it to
3 to list only what the rule of three would extract. The report keeps the
`max-results` opportunities that save most. `--top` only limits how many of
them Markdown and HTML show.

The search sees through spellings that mean the same: `b > a` reads as
`a < b` (`>=` as `<=`), `!(a == b)` as `a != b` and the reverse, any null test
(`x is null`, `null == x`, VB's `Nothing Is x`, F#'s `isNull x`) as `x == null`
and likewise for not-null, `x = x + e` as `x += e` where the language has the
operator, and `if (!c) A else B` as `if (c) B else A`, `if (a != b) A else B`
likewise (not VB's `<>`: with `Nothing`, neither `a <> b` nor `a = b` holds).
`&&` and `||` keep
their operands' order: any operand can become a parameter, so no order of
their own keeps copies together, and `o != null && o.Ok` is safe where
`o.Ok && o != null` is not. `+` and `*` keep their order: without types,
adding numbers can't be told from joining strings or an overloaded operator.
A pattern shows its first use as written, and its size counts the nodes of
the code as written, so a rewrite to a shorter spelling never drops a pattern
under `min-size`. Shared statement runs see through the same spellings;
repeated bodies, near-duplicates and clones compare the code as written.

Shared statement runs (`shared_runs` in JSON) use the same limits and have
their own `max-results` allowance. The search compares consecutive statements
in clone partners, near-duplicates and
groups of repeated bodies. Each group uses a reference copy to avoid comparing
every pair. A window match can extend past its reported lines. Whole-body
matches also cover code too short or repetitive to pass the window filters.

A run needs at least two statements. The search checks separate matching
blocks even when the longest one cannot move. A C# or VB local declaration
or F# `let` can move only if the run contains all subsequent uses. A jump,
bare `throw`, constant, `using` or `use`, or write to an outside local can
prevent extraction. C# runs respect nested block boundaries and stop at
local function declarations.

The repeated body, near-duplicate and clone reports are independent of these
extraction rules. They remain available with `--no-abstractions`. A shared
run may also appear in the abstraction opportunities.

`clones` cuts each body into windows of `window-tokens` tokens, one starting
at every token, and lists a definition when at least `min-density` of its
windows that hold more than structure (below) occur in another definition,
counting only partners that share at least `min-shared-windows` of them in C#,
`min-shared-windows-vb` in VB and `min-shared-windows-fsharp` in F#. Strings are blanked and locals are numbered by
first appearance within each window, so `a = b; c = a;` matches `x = y; z = x;`
but not `x = y; z = w;`. A window counts only if it holds more than
structure: a name other than a local, an operator such as `+`, `==` or `.`, or a
call or index of a local. Locals, keywords, literals, brackets and separators
are structure, except keywords that are operators (C#'s `is`, `as`, `typeof`,
`new`; VB's `AndAlso`, `IsNot`, `TypeOf`, `CType` and the like; F#'s `new`,
`upcast`, `downcast`). C#'s `:`, `=>`, `var`, `_` and `nameof`, VB's `NameOf`,
and F#'s `|`, `->`, `:`, `_`, `Some`, `None`, `ValueSome`, `ValueNone`, `Ok`
and `Error` are structure too. A window of `} else { return $0 ; }` or
`return true ; } } return false ;` reads the same in any method, while
`$0 = $0 + $1 ;` is the arithmetic of a copy. Structure-only windows count
neither as shared nor towards a definition's windows. On dotnet/efcore this
removes 614 of 52,274 partners, nearly all parameter lists forwarded whole
(`( $0 , $1 , … $12 )`); on dotnet/fsharp 1,037 of 7,779, nearly all long tuple
patterns such as `let (Args(a, b, c, …)) = args`. Layout doesn't count: the
same code on one line or split over several makes the same windows, which the report maps back to the
lines they span. A fifth is enough to list a long method that holds one copied
block; a lower density mostly adds methods sharing a stray window. n windows
mean `window-tokens` + n − 1 matching tokens in a row: 25 in C#, 24 in VB and
22 in F# at the defaults, past short idioms such as a guard around a logging
call. Each floor is the highest that still finds every editing scenario its
language finds at a window of 20. A config that sets only `min-shared-windows`
gets VB's and F#'s in the defaults' proportion, at least 1. Definitions with fewer than `window-tokens` + 2 body tokens aren't
judged, but can be partners. 20 is the largest window that finds at least as
many editing scenarios in every language as the 4-line windows did; 12 finds
more copies in short methods and more stray matches; see
`tests/DotnetMetrics.Tests/Fixtures/Clones/editing-scenarios`. Windows used to
be lines, `clones.window`; a config that still sets it is refused.
A partner is also left out when the tokens its shared windows cover have a
Shannon entropy under `min-entropy` bits, each local counted as one symbol.
The two can use a different number of locals there; the higher entropy counts.
When windows were lines, pairs under 2.5 bits on real projects were table-like
code: type-mapping switches of `case` and `return`, runs of
`sb.AppendLine("")` with the strings blanked, runs of closing brackets in
object mappers. Real copies scored 2.5 bits and up; on dotnet/efcore those
under 2.9 were mostly long argument lists, whose lines all read `$0 ,`. Token
windows number locals across the window, so these mostly no longer match:
dotnet/efcore's partners under 2.9 bits went from 2,781 to 385.
Each of `clone_matches` in the JSON report carries this `entropy`. To pick a floor for a
project, run with `"min-entropy": 0`, which keeps every partner, sort the
matches by `entropy` and set `min-entropy` just above the highest one that
isn't worth acting on. The lowest of the editing scenarios is 3.63 bits, so a
floor up to 3.6 keeps them all.

The Markdown and HTML reports list clones by family, not by definition: on
large projects most clone pairs are a few families of methods that all copy
the same lines, and fixing a family is one task. Each partner pair starts as
a family, and two pairs that meet at a definition join when what each shares
with it has at least `min-shared-windows` windows in common, and at least a
quarter of the larger pair's. A family lists its definitions and the lines
each shares, and its size: how many definitions, how many pairs, and the
lines its definitions share, summed. Families come largest first by those
lines. Joining through shared windows rather than through any partner keeps
a method that shares one block with some methods and another block with
others in two families instead of chaining them together, and the quarter
keeps a whole copied method out of the family of an idiom it contains.
On dotnet/efcore at the defaults, 3,987 cloned definitions make 1,903
families. Joining definitions through any partner instead makes one family of 786
definitions, mostly unrelated; joining pairs that share any window, one of
341. Without the quarter, a 172-line method copied whole
(`CommandBatchPreparer.AddUniqueValueEdges` and its copy under `eng/`) joins
a family of 159 definitions that mostly have only an indexed `for` loop in
common, and ranks it first. The `src/EFCore.Relational/Diagnostics` loggers, about 5,000 pairs
when windows were lines, are mostly in five families: 47 of them with the
other providers' logger methods in the largest (166 definitions), and
families of 28, 22, 18 and 14. On dotnet/fsharp, 2,187 cloned definitions make
1,352 families, the largest of 24 definitions.
In the JSON report, `clones` has one entry per definition, with its
`partner_count` and, in `matches`, references to its entries in
`clone_matches`, such as `{ "$ref": "#/clone_matches/12" }`. A match is what
all copies of one body share with all copies of another: its `shared_windows`
and `entropy`, and the `definitions` and `others` with their `lines`. Each of
`definitions` is a partner of each of `others`, or of each other when `others`
is empty, unless one contains the other by its lines and columns. A partner
that is too short or below `min-density` has no entry in `clones`. So a body copied 1,500 times is one
match, not a million pairs. JSON schema version 3 put `matches` and
`clone_matches` in place of each clone's `partners`.
The report also has `clone_families`, each with its `language`, `copied_lines`, `pairs`
and `definitions`, each with its `lines`; `summary.clone_families` counts them.
SARIF doesn't report clones.

The **Repeated bodies** section compares complete bodies in the same language.
It lists three kinds of groups. A fields-renamed group can overlap an exact
one. No window, density or entropy filter applies, so it finds copies too
short to be clones, such as a helper pasted into each language adapter or a
forwarding call, and copies of code the clone filters leave out.

- **Exact** numbers locals by first appearance and blanks strings. Two methods
  that compare different string constants can match. A name after a dot, a
  named argument, an initializer's member or record label, and a type are not
  locals, so `Make(count: count)` and `Make(size: size)` stay distinct. In
  F#, `name` in `f (name = v)` is a named argument when `f` is a method on a
  value, a class the file declares with such a constructor parameter or
  settable property, or a union case with such a field; when `f` is a value
  the file binds or a function FSharp.Core opens, as in `ignore(x = 1)`, it
  is a comparison. A callee the file doesn't declare is taken to name its
  arguments. An F# member's self identifier is a local. VB bodies match
  whatever their case. A C# block of one `return e;` or `e;` reads as the
  arrow body `=> e`.
- **Qualifiers differ** matches the same fields reached with and without
  `this.`, `Me.` or a self identifier: `return this.x * 3;` and
  `return x * 3;`, in one type or in two types that both declare `x`. It
  takes in the exact copies among them, which are not listed again.
- **Fields renamed** also numbers fields of the containing type in a separate
  sequence. For example, `orders.DeleteAsync(o)` and `items.DeleteAsync(i)`
  both become `#0.DeleteAsync($0)` when the receivers are declared fields.
  A group requires at least two different sequences of field names. Using
  one field twice stays distinct from using two fields. `Save` and `Load`
  stay distinct, too. Within one type, bodies that use the same field in
  different places, such as `_high - _low` and `_low - _high`, swap fields
  rather than rename them and stay distinct; across types they group. A
  local function belongs to the type around it, and types that differ only
  in namespace or number of type parameters are different types. No body is in
  two fields-renamed or qualifiers-differ groups.

The field comparison uses declarations visible in the enclosing type.
It recognizes C# fields, properties and primary constructor parameters,
VB fields and properties (case-insensitive), and F# primary constructor
parameters and class `let` values by name, and F# properties, abstract ones
included, `val` fields and record fields through a self identifier. A class `let` function is not a
field, and F# union case fields are reached only by pattern matching, never
as fields. A local, parameter or lambda parameter hides an unqualified field
where it is in scope, and only there. The field comparison skips `this.`,
`Me.`, `MyClass.` and F# self identifiers, the member's or the type's
`as self`, on declared fields, unless the body declares that identifier again. Named arguments, initializer members, record labels and
types are not fields. Nor is a field that names a member of an anonymous
object: `new { Price }` and `new { Tax }` build different objects.
A field written `@total` in C# or in double backticks in F# is the same field
as `total`, though the exact comparison tells the two apart.
Members on other objects retain their names.
It merges the parts of a partial type declared in one file, in whichever
namespace blocks, and C#'s `extension` blocks. F#'s `type T with` in
the type's own module or namespace sees the type's members, not its
constructor's parameters or `let` values, as in F#; elsewhere it sees none.
Syntax alone cannot show inherited members, or members declared in a part of a
partial type in another file; for C#, `--semantic` does.

Both comparisons include short and common bodies. Empty bodies are skipped,
and so are bodies that only read, write or return one name, such as
`int F => _f;` or `void Reset() { _f = 0; }`, however many types repeat
them: a call, a member access other than through `this`, `Me` or `MyClass`,
or an operator other than one assignment makes a body count.
`repeated-bodies.min-tokens` sets the minimum body length for all three. Groups
are ranked by tokens per body times copies beyond the first. Same-line
overload names end in `[column N]`. Only the original exact comparison
seeds the shared statement search. Field renaming has no effect on clone windows or
near-duplicate detection.

JSON schema version 3 added `repeated_bodies`, each with its `language`,
`tokens` and `definitions`, and `match`: `exact`,
`qualifiers_differ` or `fields_renamed`. `summary.repeated_bodies` counts
exact groups, `summary.qualifiers_differ_bodies` and
`summary.field_renamed_bodies` the others.

The **Parameterized bodies** section makes the same whole-body comparison
with two more sequences of slots: the methods calls invoke get `@0`, `@1`,
… and type names `^0`, `^1`, …, in order of first use. With declared fields
`north` and `south`, `north.Read<Stone>(x)` and `south.Choose<Leaf>(y)`
both become `#0.@0<^0>($0)`. Calling one method twice stays distinct from
calling two. A type name is one wherever a type stands: declarations,
`new`, casts, `is`, `as`, `typeof`, `default` and type arguments in C#;
`As`, `New`, `CType`, `DirectCast`, `TryCast`, `TypeOf … Is`, `GetType` and
`Of` in VB; annotations, `new`, `:?`, `:>`, `:?>`, type arguments and an
application of a type the file declares, `Fish(...)`, in F#. C# writes
`is not Stone`, `case Stone:` and a `Stone =>` arm as it writes constants:
there a name is a type where the file declares one. `var`, the
types C# and VB name by keyword and their F# spellings (`int`, `string`, …)
and the namespaces before a type keep their spelling, and so do `nameof`,
F#'s `typeof<_>` and the like, which the compiler works out: they are not
calls. F# operators and builders (`async { }`) are written as they are, and a
piped function, `a |> save`, is called. Member reads and receivers that are not fields keep their spelling
too, so `Console.WriteLine(a)` and `Debug.Trace(a)` stay apart. Indexing is
no call: VB writes `Names(0)` as it writes a call, and reads it as indexing
when `Names` is a local, or a field or property the file declares and no
method of the file takes that name; a member of another file reads as a
call. F#'s `xs[0]` indexes. VB names match whatever their case, and the
report spells them as the code first does.

A name that is both a type and a member of the current type, such as
`Color` in a class with a `Color Color` property, reads as the type before a
member a type of that name in the file declares static (`Shared`, a VB
module's or an enum's): `Color.FromName(s)` reaches the type, `Color.Darken()`
the property. It reaches a nested type the same way. A VB module can't be a
local's type, so a local of its name hides it. Any other type hides a local
of its name that has another type, where the member is its `Shared` or static
one. Where that type is declared in another file, syntax cannot
tell, and the name reads as the property's field slot. F# reaches properties
only through a self identifier, so the question does not arise there.
A group needs a call or type slot that varies; groups where only fields vary
stay with repeated bodies. The Varies column lists the names each varying
call, type and field slot takes, such as `@0 = Blue, Turn / #0 = east, west`. Alike structure can hide different operations: read the calls
before sharing code. `this.Run(a)` and `Run(a)` read alike, as do `Me.`
and `MyClass.` calls in VB; an F# member always names its self identifier,
so a bare call there is a function's. As among repeated bodies, bodies of one
type that swap its fields stay apart, whatever they call. A repeated-body group whose copies all
belong to one parameterized group is listed there and not again under
repeated bodies. The section follows the same test and generated-file
selection as repeated bodies, and supplies no seeds to the shared statement
search.

`parameterized-bodies.min-tokens` (default 20) is the fewest body tokens a
copy has. The method that would replace the copies takes the varying call or
type as an argument, `Shared(s, x => x.Plant(s))` or `Shared<Acorn>()`,
about ten tokens, so a shorter body is about as long as the call replacing
it: at 0, every one-line forwarder in a type, `_bed.Plant(s)`,
`_bed.Prune(s)`, `_hose.Spray(s)`, made one group. A body that is one
call and nothing else, returned, awaited or a statement, as
`_bed.Plant(s)`, `_log?.Write(s)` or F#'s `Some x` and `x |> save`, stays out
at any length when its arguments are simple: only they make it long, and the
shared method would take them all again. Simple are names, member reads by `.`
or `?.`, literals and strings without holes, `null` and `default`, `typeof`,
`sizeof` and `nameof`, VB's `AddressOf`, tuples of these, and any of them
named, `ref` or `out`. Casts, `checked` and type arguments don't matter. A
second call, `new`, an operator, comparison or index, a branch, loop, query or
lambda, an awaited argument, `throw` or `yield` is more than that. The code's
syntax decides, the same in every language.

The longest bodies come first, and among equals the one with most copies.
Ranked by tokens repeated, as repeated bodies are, eighty copies of a
one-line method would come before two copies of a long one, though sharing
the long one saves more at each place.

JSON schema version 3 added `parameterized_bodies`, counted in
`summary.parameterized_bodies`. Each group has `language`, `tokens`,
`varies`, the kinds of slot that vary (`calls`, `types`, `fields`), and
`instances`, each with its `definition` and the `calls`, `types` and
`fields` in slot order.

#### Lint rules

| Rule | Default | Flags |
|---|---|---|
| `empty-catch` | warning | an empty `catch`/`Catch` block, or F# `with _ -> ()` |
| `rethrow-caught` | warning | `throw ex;` (VB `Throw ex`) on the caught exception, which resets the stack trace |
| `throw-without-inner` | warning | a new exception thrown in a `catch` (F# `with` handler) without the caught one as an argument; F# `failwith` and kin only where the handler names the exception. The caught exception counts only when passed whole, perhaps cast, inside a nested call or collection, or as an initializer value: `ex.Message` doesn't (philips-software PH2091) |
| `async-void` | warning | `async void` (VB `Async Sub`) outside an event handler |
| `gc-collect` | warning | `GC.Collect()` |
| `blocking-wait` | info | `.Wait()` and `.GetAwaiter().GetResult()` |
| `count-for-any` | info | `.Count()` compared to 0 |
| `string-concat-in-loop` | info | a string grown with `+=` (VB `&=`) in a loop |
| `list-append-single` | info | F# `acc @ [x]` |
| `length-for-empty` | info | F# `List.length xs = 0` |
| `complex-condition` | info | a condition with 4 or more `&&`/`\|\|` (VB `AndAlso`, `OrElse`, `And`, `Or`) in an `if`, `elif`/`ElseIf`, loop, ternary or `when`, lambdas in it left out (philips-software PH2092) |
| `repeated-discriminator` | info | two functions of one language, even across files, branch on the same set of at least three distinct names or string values in C# `switch` statements or expressions, VB `Select Case`, or F# `match`, `match!` or `function`. Includes grouped alternatives. Compares full names as written (case-insensitive in VB) without resolving symbols. Ignores the subject, order, guards, F# case payloads and default or wildcard arms. Skips decisions with other labels, including numeric and Boolean literals |
| `inconsistent-boundary` | warning | two functions of one language, even across files, disagree on whether a comparison includes equality (`age >= 18` vs `18 < age`). Matches simple identifiers and dotted names against Int32 literals above 1. Also compares two different names if at least one starts with a multi-character identifier beginning with an uppercase letter, as in `item.Depth < Limits.MaxDepth`. Matches by spelling without resolving symbols. VB ignores case when matching names and needs only one matching comparison to show the capitalized name. Opposite directions do not conflict |
| `overlapping-literal-sets` | info | two functions of one language, even across files, share at least three distinct literal values and differ by one addition, removal or replacement. Checks equality joined by OR and inequality joined by AND, grouping comparisons by simple identifier within each chain. Also checks all-literal C# and VB array and collection initializers, C# collection expressions and F# lists and arrays. Uses string, character and Int32 literals. Ignores order and duplicates. Limits chains to 32 distinct values per identifier and collections to 32 items |
| `duplicate-predicate` | info | the same compound condition in two or more functions of one language, even across files. Checks logical AND or OR at the root of conditions, direct returns, C# expression bodies and F# bindings. Compares tokens in order, ignoring comments, whitespace and outer parentheses, and keeps names and literal values. Skips token keys over 4096 characters |
| `commented-out-code` | info | a run of whole-line comments, at least half of which read as code and not as prose, reported at its first line; doc comments left out. An ignore marker covers the code after it, not comments, so turn the rule off instead (philips-software PH2132) |
| `interchangeable-parameters` | info | the first parameter in each run of three or more consecutive parameters with the same explicit primitive type (numbers, characters, strings or Booleans). Uses built-in type spellings, including annotations on F# tupled and curried parameters |
| `positional-boolean` | info | each unnamed Boolean literal in a call or constructor, including F# curried and tupled calls. Syntax alone cannot tell a mode switch from a data value |
| `redundant-resolution` | off | a function both reads a classification such as `item.Kind` and calls a classifier on another member of the same dotted receiver, as in `ResolveKind(item.Name)`. Reports the call in either source order. Matches `Resolve`, `Classify` or `Parse` followed by `Kind`, `Role`, `Type`, `Status`, `State`, `Category` or `Classification`, ignoring case for these names. Compares receiver paths as written (case-insensitive in VB). Checks one-argument C# and VB calls, F# direct applications and `\|>` pipelines. Syntax cannot distinguish validation from recomputation or track shadowing and mutation |
| `dependent-optionals` | off | two functions in one language check or initialize the same two distinct members together, in either order. Checks use direct operands of `&&` or `\|\|` (VB `AndAlso` or `OrElse`) with the same receiver rules as `correlated-booleans`, ignoring parentheses and a single negation per operand. Recognizes `HasValue`, C# `==`, `!=`, `is` and `is not` with `null`, VB `Is` and `IsNot` with `Nothing`, and F# `IsSome`, `IsNone`, `Option.isSome` and `Option.isNone`. Counts object initializer members set to `null` or `Nothing` and F# record fields set to `Some` or `None`, skipping initializers with over 32 such fields. Two object initializers must share the same written type or both omit it. F# records match by field names. A check and an initializer match by field names alone, so unrelated types can match |
| `correlated-booleans` | off | two functions of one language, even across files, test the same two distinct fields or properties as direct operands of `&&` or `\|\|` (VB `AndAlso` or `OrElse`). Ignores operand order, parentheses and a single negation per operand. Matches recognized fields of the enclosing type, including bare names, or members with the same dotted receiver spelling (case-insensitive in VB). Receiver types can differ and the flags may be independent |
| `sentinel-value` | off | two functions of one language, even across files, substitute the same Int32 literal (`-1` or `0`) or empty string for a missing value with the same identifier or dotted name. Checks C# `??`, VB two-argument `If` and F# `defaultArg` and `Option.defaultValue` (including a value piped into the latter). Matches spelling (case-insensitive in VB) without resolving symbols. A fallback can be a valid default |
| `bool-literal-comparison` | off | `x == true`, `x = false` |
| `test-without-assertion` | info | a test with no call the assertion patterns match, a vacuous one aside; a local function's calls (F# `let` helper's) count when the test names it, a lambda's always. Expecto and Fuchu property tests are exempt. The other test rules read the same calls |
| `vacuous-assertion` | warning | a call the assertion patterns match, named `True`, `IsTrue` or `isTrue`, with the literal `true` first, or anywhere if every argument is a literal; or `False`, `IsFalse` or `isFalse` with `false`: `Assert.True(true)`, F# `Expect.isTrue "message" true`. It doesn't count as an assertion |
| `empty-test` | warning | a test whose body holds no statements (F# `()`); it gets this instead of `test-without-assertion` |
| `skipped-without-reason` | info | a test skipped by `Ignore`, `Explicit` or `Skip = ...` without saying why, or an Expecto pending test (`ptest`, `ptestList`), which can't say |
| `sleep-in-test` | info | `Thread.Sleep`, `Async.Sleep`, or `Task.Delay` awaited or waited on (`await`, F# `do!`, `let!`, `Async.AwaitTask`, `.Wait()`, `Async.RunSynchronously`), in a test's body |
| `missing-docstring` | off | a public C# or VB method with no XML doc comment |
| `redundant-ignore` | info | an ignore marker that leaves nothing out |

The test rules from `vacuous-assertion` to `sleep-in-test` take their ideas from
[philips-software/roslyn-analyzers](https://github.com/philips-software/roslyn-analyzers)
(PH2055 and PH2056, PH2050, PH2013, PH2020; PH2012 for timeouts), read from syntax alone.

#### Tests

A test is a method a test attribute marks: `[Fact]`, `[Theory]`, `[Test]`,
`[TestCase]`, `[TestCaseSource]`, `[TestMethod]`, `[DataTestMethod]` or
`[Property]`, plus any `extraTestAttributes` the config names; or an Expecto or
Fuchu test written in a `[<Tests>]` value (below). The JSON report's `tests`
object lists them:

- `cases`: one per test, ordered by `id`, the name test runners give it
  (namespace, containing types joined by `+`, generic types with their arity,
  so ``Shop.Tests.OrderTests+Nested`1.Inner``). Each has its `framework` (from
  its attributes, else the file's imports), `traits` (`Trait`, `Category` and
  `TestCategory`, on the test or its types), whether it is `parameterized`, its
  `assertions`, `skipped` (`null`, or `{ "reason": ... }` with the reason
  `null` when none is given) from xUnit's `Skip = ...`, NUnit's `Ignore` and
  `Explicit` and MSTest's `Ignore`, on the test or, for `Ignore`, its types,
  `timeout_ms` when xUnit's `Timeout = ...`, `Timeout(ms)` or NUnit's
  `MaxTime(ms)` gives it as a literal, else `null`, a `source_hash` (SHA-256 of its text, attributes included) and
  `refers`, the production functions it refers to, itself or through other
  test code such as helpers and base classes. With test runs to read, it has
  a `history`: `runs`, `failures`, `last_failure` and `median_duration_ms`,
  each `.trx` file counting as one run and a parameterized test's data rows
  as one result. A run in which a test was skipped or came to no verdict
  isn't one of its runs. A VB test's id lacks the project's root namespace,
  which isn't in the source; its history is still found by the end of the
  name.
- `similar`: pairs of tests that read alike, closest first: the cosine of
  their TF-IDF word vectors over their text, with the words of their names and
  assertions counted twice. A word more than half the tests use is dropped, so
  a suite needs at least four tests for a pair. Each pair is among the
  `max-neighbours` closest of one of its tests.
- `unreached`: production functions no test reaches, directly or through
  other code. Calls resolve by name, and a name several functions share counts
  as reaching each, as does a call through an instance such as `b.Execute()`,
  so these are functions no test can reach by name. Setup and teardown in test
  code (constructors, `Dispose`, `DisposeAsync`, `InitializeAsync`, and members
  marked `[SetUp]`, `[OneTimeSetUp]`, `[TestInitialize]`, `[ClassInitialize]`
  and their teardown counterparts) run without being named, so what they reach
  counts as reached, and a test refers to what those of its own type call.
  Operators, finalizers, indexers, constructors not named after their type
  (VB's `New`, F#'s `new`), overrides, interface members and entry points,
  which code calls without naming them, are left out; in a type that reached
  code names or reaches into, they count as reached, and so does what they
  call. A queue entry for a listed function says so. With no tests, the list
  is empty.

An assertion is the whole call chain around a call that matches one of
`assertionPatterns`: `*` matches any text, and a pattern matches the invoked
expression or its last name, regardless of case in VB. The defaults are
`*Assert.*`, `*.Should*`, `should*`, `Verify*`, `Received*`, `Expect.*` and
`test`; a config list replaces them. Patterns match the text of the call, so
after `module E = Expecto.Expect`, add `E.*`, and for calls written
`Expecto.Expect.equal`, add `Expecto.Expect.*`.

The Markdown and HTML reports summarize this. The full inventory is in the JSON only.

##### Expecto and Fuchu tests

Expecto and Fuchu tests are values. In an F# file that opens `Expecto` or
`Fuchu` (the first of the two it opens decides), a module-level `let` without
arguments that `[<Tests>]` marks is read for them. (A `[<Tests>]` function,
`let tests () = ...`, is one test, as any attributed function is.) What is read:

- `testList`, and Expecto's `ptestList` and `ftestList`, holding a list or
  array literal of items, `yield` ones included; `let`s among the items bind
  helpers of the value;
- tests: `test`, `testCase`, `testProperty` and `testPropertyWithConfig` (label
  second), and Expecto's `testAsync`, `testTask`, `testCaseAsync`,
  `testCaseTask` and `testPropertyWithConfigs`, each with its `p` (pending) and
  `f` (focused) variants;
- Expecto's `testSequenced`, which adds nothing to the name.

A form is applied directly or through `<|`, its function bare or qualified by
`Expecto.` or `Fuchu.`. It counts only as the value itself or an item of a
list form, so a `test` call inside a test, a function or an unmarked value is
none. Its label must be a string literal.

Each test is a unit of kind `test` inside the value, its body measured as its
own and no longer as the value's code; the value keeps only what lies outside
its tests. Its `id` is the labels from the outermost list down, joined as the
runner joins them: Expecto with `.` (`orders.nested.inner`), Fuchu with `/`
(`orders/nested/inner`), with no namespace or module. Its name is the value's
followed by its label (`Shop.Tests.OrderTests.tests.adds two`), and it sits
where its form's function is named. Its `assertions` come from its body, the
form's own call aside. Property tests are `parameterized` and need no
assertion, since FsCheck checks what they return. Pending ones, and everything
under a `ptestList`, are skipped with no reason. Focused ones are ordinary
tests. Its history is under its whole id, as YoloDev.Expecto.TestSdk records
it; a `[<Tests>]` value that is a single test is also looked up after the
assembly name, the `<AssemblyName>` of the nearest `.fsproj` above the file,
else that file's name. Fuchu has no test adapter, so its tests have no history.

Reading syntax alone leaves these out:

- tests built by code: `List.map`, `for` comprehensions, `yield!`, helper
  functions that return a test, and labels that aren't literals;
- lists composed of other values: `testList "all" [ Orders.tests; Billing.tests ]`
  reads nothing from `Orders.tests`;
- a runtime `skiptest "why"`: such a test counts as not skipped;
- `testTheory`, `testParam`, `testFixture`, `testLabel`, `testSequencedGroup`,
  `etestProperty`, `testCaseWithCancel` and `testPropertyWithConfigStdGen`;
- Expecto configured in code to join names with `/`: ids differ from the run's
  names, so history isn't found;
- a single top-level test whose project file isn't above it, or whose assembly
  name is set elsewhere (`Directory.Build.props`, the command line): its history
  isn't found.

#### Ignore markers

A comment that starts with `dotnet-metrics:ignore` (after `//`, `/*`, `(*`,
`'` or `REM`) covers the member or statement after it. Optional rule names limit it to those rules:

```csharp
// dotnet-metrics:ignore
public void Parse(Token[] tokens) { ... }       // no lint, queue or cleanup findings

// dotnet-metrics:ignore lines, cyclomatic
public string Render(Result result) { ... }    // only those rules
```

```fsharp
// dotnet-metrics:ignore params
let create a b c d e f = ...
```

```vb
' dotnet-metrics:ignore cognitive
Public Function Route(request As Request) As Response
```

## How C#, F# and VB are read

C# and Visual Basic come from Roslyn's syntax trees. F# comes from the untyped
syntax tree and tokenizer of FSharp.Compiler.Service. None of them needs the
project to build or its packages to restore. A solution that mixes languages is
one project to the analysis: coupling and calls cross between C#, F# and VB
files.

| | C# | F# | Visual Basic |
|---|---|---|---|
| Units | methods, constructors, operators, properties and indexers with bodies, local functions | module `let` functions, members, class `let` functions, local functions, Expecto and Fuchu tests in `[<Tests>]` values | `Sub`s, `Function`s, `Sub New`, operators, properties and events with bodies |
| Compared for copies only | | `let` values that hold code (below) | |
| Decisions (cyclomatic) | `if`, `?:`, loops, `catch`, `case` labels, switch-expression arms except a bare `_`, `&&`, `\|\|`, `??`, `??=`, `?.`, `and`/`or` patterns | `if`/`elif`, every `match` clause after the first, `when` guards, `with` handlers, loops, `&&`, `\|\|` | `If`/`ElseIf`, `If(c, a, b)`, `If(a, b)`, loops, `Catch`, `Case` except `Case Else`, `AndAlso`, `OrElse`, `?.` |
| Closures (nest, add nothing) | lambdas, anonymous methods | `fun`, `function`, object expressions | `Function`/`Sub` lambdas |
| Helpers (measured apart) | local functions | `let` with arguments inside a function | none: VB has no local functions |

An F# `let` without arguments is a value, not a function. Module and class
`let` values that hold code are searched for near-duplicates, clones, repeated
and parameterized bodies, shared statement runs and abstractions, against
functions too. They count nowhere else: function counts, complexity, the queue,
the call graph, cleanup and tests leave them out. A value holds code when its
expression has, at any depth, one of these:

- a local `let` or `use`, a branch, a loop, or statements in sequence;
- a lambda, a composition (`>>`, `<<`), or an object or computation expression.

Everything else stays out: literals, names, calls, pipes between
these, and lists, tuples and records of them, so `Regex "[a-z]+"`,
`[ Country.Sweden; Country.Norway ] |> Set.ofList` and `orders |> parse |> validate`
aren't compared. A `[<Tests>]` value with
tests that are units isn't compared itself. Any other value that makes tests,
such as an unmarked `testList` or a `[<Tests>]` value whose tests are all built
by code, is test code. A type's `do` blocks,
`member val` initializers and code at the top of a module aren't compared.

Without a semantic model, the call graph and cleanup go by name. A reference
resolves to a method of that name in the same type, else the same file, else
the only one in the project. `Type.Method` resolves within that type, and a
qualifier that names no project type, such as `List.map`, resolves to nothing.
Overrides, interface implementations, attributed members, operators, VB
`Handles` event handlers and public members of types with a base list are never
cleanup candidates. VB members are `Public` unless they say otherwise, so only
an explicit `Private` makes one private. VB code names things regardless of case, so a
reference from a VB file matches `Helper` whether it is written `helper` or
`HELPER`, and so do its type names and `Imports`. C# and F# references match
only as written.

VB marks a `ByRef` parameter only where it is declared. The abstraction search
takes an argument as written to when a method of that name in the same file takes
it `ByRef`, or when it is the last one of a `Try…` method, such as
`Integer.TryParse`. Any other call is read as if it left its arguments alone, so
check a pattern that passes a variable to a `ByRef` parameter declared in another
file, or use `--semantic`. In a pattern, `:` parts the statements that stood on lines of their own.
Patterns never mix languages.

### With `--semantic`

`--semantic` type-checks the C#, F# and VB projects under the directory, and
reads three things from the types where syntax guesses:

- C#: whether a name, alone or after `this.`, is a field or property of the
  type around it. Syntax sees those its file declares there, and misses the
  inherited ones and those in another part of a partial type, so repeated
  bodies that differ only in such fields are missed.
- F#: whether the name in `f (name = value)` is a named argument, a parameter,
  field or settable property of what is called, or a value compared. Syntax
  goes by what the file says `f` is, and takes an argument given to a
  function of another file for a named argument, so `check (x = 1)` is
  guessed wrong when `check` is a function.
- VB: which arguments a call or `New` passes `ByRef`, for the overload the
  compiler picks, methods from referenced assemblies included.

Each `.csproj`, `.fsproj` and `.vbproj` is restored and given a design-time build with
`dotnet msbuild`, as an IDE does, which writes to its `obj/`. The compiler's
command line it gives is checked with FSharp.Compiler.Service or compiled with
Roslyn. A project is checked against the projects it references as they now
read, so they need not be built. The exception is an F# project that a C# or VB
one references: that needs a built DLL. A project that fails to restore, build
or check leaves its files to syntax, as does a project referencing one that is
neither built nor checked with it, a file in no project and a name or call the
check couldn't resolve.
C# and VB projects' source generators run, as in a build; one that is a project
of its own has to be built. A project with several
target frameworks is read for its first; one that references it is checked
against the framework it needs. A file several projects compile keeps what they
agree on.
What was loaded, what failed and where the types overturned the syntax goes
to stderr. The report itself has the same shape. Restoring needs the SDK the
project's `global.json` names.

## Not ported

- EDN output is gone. The JSON report is the full machine-readable output and
  what `--baseline` reads.
- Unused `using`/`open` detection: it needs a semantic model to be right.

## Development

```console
dotnet build
dotnet run --project tests/DotnetMetrics.Tests
```

The tests use [Fuchu](https://github.com/mausch/Fuchu), with
[FsCheck](https://fscheck.github.io/FsCheck/) properties through Fuchu.FsCheck.
They run as a console program rather than under `dotnet test`; pass `/m` to run
them in parallel. Assertions are Fuchu's `Assert.Equal` and `failtestf`,
wrapped in a small `Check` module in `tests/DotnetMetrics.Tests/Support.fs`.

CI checks the ten rules in [.github/design-lints.json](.github/design-lints.json)
on this repository, including tests and excluding copied fixtures. The job summary
shows each count. Download the `design-lints` artifact for file and line numbers
and any read errors. Informational findings are advisory. An analyzer failure,
unreadable file, empty scan or `inconsistent-boundary` warning fails the check.
To reproduce it after building, run from the repository root with `jq` installed:

```console
dotnet run --project src/DotnetMetrics --no-build -- . /tmp/metrics.json --config .github/design-lints.json --no-git --no-abstractions
bash .github/design-lints.sh /tmp/metrics.json /tmp/design-lints.json
```

The project uses [FSharpPlus](https://github.com/fsprojects/FSharpPlus) where it
fits, for example in config validation, which accumulates every error with
`traverse` and `zapp`.
[Fleece](https://github.com/fsprojects/Fleece) writes the SARIF log and reads a
`--baseline` report back; the JSON report itself is written by `Json.fs` as it
is walked, since on large projects it is too big to build whole.

### Agent skills

The [FSharpPlus](.agents/skills/fsharpplus/SKILL.md) and
[Fleece](.agents/skills/fleece/SKILL.md) skills live in `.agents/skills/`,
where Codex discovers them. GitHub Copilot and Claude Code have entry points
in `.github/skills/` and `.claude/skills/` that link to the same guides.
Edit the shared guides, references, and scripts in `.agents/skills/`. If a
skill's description changes, update its discovery entries as well.

### Benchmarks

`benchmarks/run.sh` runs the analyzer with `--format json --no-git` on pinned
commits of dotnet/fsharp, dotnet/aspnetcore, dotnet/efcore,
VirtoCommerce/vc-platform and nopSolutions/nopCommerce, and compares
with `benchmarks/results.json`. It isn't run in CI. It needs `git`, `jq` and
`/usr/bin/time`, and runs each analysis under a `systemd-run` memory cap
(`BENCH_MEMORY_MAX`, default 4G) when it can.

```console
benchmarks/run.sh                                   # all five, cloned into ~/.cache/dotnet-metrics-bench
benchmarks/run.sh aspnetcore=../aspnetcore          # an existing checkout at the pinned commit
benchmarks/run.sh virtocommerce nopcommerce         # the two commerce projects, many similar
                                                    # controllers, factories and plugins
BENCH_EFCORE=../efcore benchmarks/run.sh efcore     # the same, through the environment
benchmarks/run.sh --update aspnetcore               # record this run as the new results
```

It records wall time and peak memory, and counts: files analyzed and not
analyzed, functions, source lines, tests and the files that hold them,
generated and excluded files left out by rule, near-duplicate pairs, clones,
clone families, repeated-body groups of each kind, parameterized-body groups,
abstraction opportunities and shared statement runs. It prints what changed since the recorded results. Time and
memory are only reported; counts that differ exit 3, so a change that moves
them is either a bug or recorded with `--update`.

## License

Distributed under the [Eclipse Public License 2.0](LICENSE), as jolt-metrics is.
Ported from jolt-metrics, Copyright (c) its authors. The SARIF output follows
jolt-metrics' port of clj-kondo's, Copyright (c) Michiel Borkent, distributed
under the Eclipse Public License 1.0.

# Notes for agents

## Let types carry the design

From Scott Wlaschin's *Domain Modeling Made Functional* and Edwin Brady's *Type-Driven Development with Idris*. These rules hold for code you add or change. Older code breaks some of them: don't copy it, and propose a wider restructuring as a change of its own.

- **Type, define, refine.** Write the types and signatures first, then fill in one case at a time. If the code then needs a flag, a special case or a second pass, the type is probably wrong: change the type and define again. When fixes to one place keep bringing new edge cases, revisit the design before adding another fix. Get the user's agreement before dropping or narrowing a requested feature.
- **Name what the domain names.** Use a union for a fixed set of choices, as `FunctionMetrics.Kind` uses `DefinitionKind`. Use an enum for flags or bulk data. Introduce a type when it prevents a mistake, enforces a rule, distinguishes concepts or avoids repeated decisions. Keep a primitive when wrapping it adds none of these benefits. Prefer structs for wrappers stored in bulk.
- **Name the alternatives.** A Boolean suits an independent yes-or-no fact. When it selects a behavior, give the alternatives names. Calls like `unitsOf ... true false` force readers to look up both parameters. When several flags describe one state, use a union with just the valid combinations.
- **Make arguments hard to swap.** When several arguments of the same type mean different things, consider a record with named fields. Watch for long runs of counts, thresholds or coordinates.
- **Make illegal states unrepresentable.** Put data in the union case it belongs to. Don't use `null`, `-1`, `""` or a zero for "not known", or a field that only counts when another is set. A sentinel in a hot loop or a flat array is fine if it stays inside the module.
- **Derive dependent values.** Store the facts that determine the answer. `Coupling.Counts` derives instability and its band from incoming and outgoing dependency counts.
- **Keep independent classifications separate.** A name can look local to a clone window yet refer to a field outside a local's scope. `BodyToken.Window` tells the window how to count it. `BodyToken.Role` records what it means at that occurrence.
- **Give each stage its own type.** `Core.measure` returns a `MeasuredFile`. `Core.linkFiles` adds project context, including coupling, to produce `FileMetrics`. Don't invent placeholder values for a later pass to replace.
- **One owner per decision.** When two parts of the program must change together because they encode the same rule, give that rule one owner. Share the decision even when the implementations look different. For example, queue scoring and the threshold table both use the boundaries in `Rules.fs`.
- **Decide once and keep the answer.** Interpret syntax, names, command-line arguments and JSON at the boundary. Match on domain types inside the analysis and convert to external labels when writing output. Preserve unfamiliar input where compatibility requires it, as `QueueKind.UnknownBaselineKind` does. Don't resolve the same name again in each rule.
- **Write total functions.** Match every case of our own unions without `| _ ->`, so that a new case fails the build. For an ordinary enum, match each named value and let the wildcard raise. For flags, check for unknown bits and accept valid combinations even when they have no name. Syntax trees have too many kinds to name: there the wildcard still visits the children and answers "unknown", which gives no finding or, for effects, may do anything. A failure the caller should handle is an `Option` or a `Result`; only what fails a whole file, as `LargeStack.guard` does, is an exception.
- **Compute values, then combine them.** A stage is a function from one type to the next, and a whole's result is made from its parts' results. In a tree walker, collect them in one local buffer: a list per level is quadratic. Keep files, git and MSBuild at the edges, out of the analysis.
- **Keep mutation inside a function.** A local table or stack is fine for speed or deep trees. State that several steps share isn't: if steps must run in order, let each take what the one before returns.
- **Check the rest.** What F#'s types can't say goes behind a private constructor that checks it, or into an FsCheck property, as `EffectsTests` has for commuting.

## Reuse, don't re-implement

- **Hashing:** a hash that must be stable across processes goes through `Fnv` (`src/DotnetMetrics/Fnv.fs`, 64-bit FNV-1a). `String.GetHashCode` changes from run to run. Don't write the FNV constants out again.
- **Normalized tokens:** `Syntax.normalize` (near-duplicates, compression) and `Syntax.bodyTokens` (clone windows) share `Syntax.literals`, which folds the pieces of one string literal into one. Change string handling there, once.
- **Per-language thresholds:** a threshold that differs by language is a key with a language suffix, such as `clones.min-shared-windows-vb` or `duplicates.min-tokens-fsharp`. Each needs:
  - a typed default in `Thresholds.initial` and a field in `Thresholds.settings` that validates, reads and writes it
  - `following` on that field so a base override scales the language-specific default unless explicitly set
  - one language selector in the consuming module, such as `Clones.sharedWindows` or `Compression.minimumTokens`

- **Deep syntax trees:** a generated table or long block nests tens of thousands of levels, and a stack overflow kills the whole run. Each file is analyzed on `LargeStack.run`'s 256 MB stack. A new recursive walker calls `LargeStack.guard ()` once per level, so a tree too deep even for that fails only its file. It also must not build a list per level, which is quadratic on a long block (see `FSharpLang.gather`).

## Keep libraries out of the analysis

- **No code for one assertion library.** Don't resolve a library's modules or encode its argument orders. Which calls are assertions is data: `Inventory.defaultAssertionPatterns` and the `assertionPatterns` setting. Reading Expecto's `Expect` through opens, abbreviations and shadowing grew into a name resolver that served two lint rules, and was removed.
- **Finding the tests may know the framework**, such as `[<Fact>]` or Expecto's and Fuchu's tests written as values, since without it they aren't seen at all.
- **A rule reports only what the code shows.** If a finding depends on something the call doesn't tell, such as which argument a library takes first, leave it out: a wrong one sends an agent to change correct code.

## Solve the problem, not the check

- **Fix the cause, for every valid input.** Passing tests are evidence, not the goal. Don't add a branch that only fits a test's snippet, a review comment's example or one analyzed repository. Try another construct with the same problem, in each language the rule covers.
- **Protect the tests.** Add new cases as new tests or table rows. Change what an existing test expects only when the task changes that behavior, and name the test and the reason in the commit message. Don't get to green by skipping or deleting a test, narrowing its input, or loosening a time limit or threshold. Don't run `benchmarks/run.sh --update` until you can explain every count that moved.
- **A test offered as proof of a change must fail without it.** For a bug, write it first and see it fail for the reported reason; otherwise run it against the previous code. A guard that passes before and after is welcome, but say that is what it is.
- **Use valid language constructs and library APIs in test examples.** Snippets may leave out surrounding declarations and imports. Check doubtful ones against the real compiler or library: `module F = Expecto.Flip` doesn't compile, because `Expecto.Flip` is a namespace.
- **When a test or the README contradicts the task, and the task doesn't clearly call for changing it, stop and ask.** Show the smallest example and both expected results, and change neither until it is decided.
- **Report what the tool couldn't read.** A file that can't be analyzed is listed under `Files not analyzed` with its reason, and a project that fails to load goes to stderr with its. Don't swallow the exception or drop the file.
- **Don't shrink the task silently.** If an approach fails, find out why and try a different one. If part can't be done, say which, what blocks it and what would unblock it. An honest partial result beats a finished-looking wrong one.
- **Verify behavior-preserving refactors.** Run the old and new builds on the same source snapshot with the same options. Compare reports, including findings, skipped files and errors, and check stderr for project failures. Explain every difference. Verify and commit each independent refactor separately.

Before calling a code change done:

1. Run the full suite and check that the number of tests is the earlier number plus those you added, less any you removed on purpose.
2. Run the tool on real code the change affects, under the memory cap below. Read the findings and `Files not analyzed`: the exit code is 0 even when files fail to parse.
3. Read the whole diff against the rules above. For anything larger than a small fix, give an independent reviewer just the task and the diff for a fresh review. If no reviewer is available, make a separate pass against the original task and report that you reviewed it yourself.
4. Say what you ran and what came out, what you didn't check, and what still doesn't work. Never report a check you didn't run.

## Running

- Run the tests with `dotnet run --project tests/DotnetMetrics.Tests`. `dotnet test` exits 0 but prints no results, so a pass there proves nothing.
- The dev VM has 2 cores, 7.7 GB of RAM and no swap. One analyzer run on dotnet/efcore or dotnet/fsharp peaks at 2–3 GB, and two at once got the OOM killer to take down the whole tmux session. Run one at a time, never alongside a build, and under a cap:
  `systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=0 <analyzer> <repo> <out>`
- A JSON report on efcore is over 1 GB: write it to a file, which `Program` streams, rather than to stdout or through `Json.render`, which hold it whole.
- To check that a change leaves a report the same, compare a section of it, not the whole file: loading a 1 GB report with `json.load` can run the VM out of memory. Read it with `mmap` and decode only the section (`"abstractions"`, `"unusual_files"`, `"cleanup"`, …) you are comparing.
- On this VM a stage's time varies 10–30% between runs of the same code. Judge a change by `benchmarks/run.sh`'s counts and by the output, not by one run's timings. To time a change, add timers inside the stage and run both builds one after the other.
- To find repetition in the tests, run dotnet-metrics on itself with `--include-tests --exclude 'tests/DotnetMetrics.Tests/Fixtures/**'`: the fixtures are copies on purpose.

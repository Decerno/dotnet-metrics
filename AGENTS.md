# Notes for agents

## Reuse, don't re-implement

- **Hashing:** a hash that must be stable across processes goes through `Fnv` (`src/DotnetMetrics/Fnv.fs`, 64-bit FNV-1a). `String.GetHashCode` changes from run to run. Don't write the FNV constants out again.
- **Normalized tokens:** `Syntax.normalize` (near-duplicates, compression) and `Syntax.bodyTokens` (clone windows) share `Syntax.literals`, which folds the pieces of one string literal into one. Change string handling there, once.
- **Per-language thresholds:** a threshold that differs by language is a key with a language suffix, such as `clones.min-shared-windows-vb` or `duplicates.min-tokens-fsharp`. Each needs:
  - a default and a check in `Thresholds.fs`;
  - a `following` line in `Thresholds.withDefaults`, so a config that sets only the base key scales the language's value in proportion to the defaults;
  - one function giving the key and default by language, like `Clones.sharedWindows`.

  Known exception: near-duplicates still pick `min-tokens-fsharp` inline in `Core.fs`. Give it such a function if you add another language to it.

- **Deep syntax trees:** a generated table or long block nests tens of thousands of levels, and a stack overflow kills the whole run. Each file is analyzed on `LargeStack.run`'s 256 MB stack. A new recursive walker calls `LargeStack.guard ()` once per level, so a tree too deep even for that fails only its file. It also must not build a list per level, which is quadratic on a long block (see `FSharpLang.gather`).

## Keep libraries out of the analysis

- **No code for one assertion library.** Don't resolve a library's modules or encode its argument orders. Which calls are assertions is data: `Inventory.defaultAssertionPatterns` and the `assertionPatterns` setting.
- **Finding the tests may know the framework**, such as `[<Fact>]` or Expecto's and Fuchu's tests written as values, since without it they aren't seen at all.
- **A rule reports only what the code shows.** If a finding depends on something the call doesn't tell, such as which argument a library takes first, leave the finding out rather than guess: a wrong one sends an agent to change correct code.
- **When fixes to one place keep bringing new edge cases, question the approach** before handling the next one. Reading Expecto's `Expect` through opens, abbreviations and shadowing grew into a name resolver that served two lint rules, and was removed.
- **Use valid language constructs and library APIs in test examples.** Snippets may omit surrounding declarations and imports. Check doubtful constructs against the real library. For example, `module F = Expecto.Flip` doesn't compile because `Expecto.Flip` is a namespace.

## Running

- Run the tests with `dotnet run --project tests/DotnetMetrics.Tests`. `dotnet test` exits 0 but prints no results, so a pass there proves nothing.
- The dev VM has 2 cores, 7.7 GB of RAM and no swap. One analyzer run on dotnet/efcore or dotnet/fsharp peaks at 2–3 GB, and two at once got the OOM killer to take down the whole tmux session. Run one at a time, never alongside a build, and under a cap:
  `systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=0 <analyzer> <repo> <out>`
- A JSON report on efcore is over 1 GB: write it to a file, which `Program` streams, rather than to stdout or through `Json.render`, which hold it whole.
- To check that a change leaves a report the same, compare a section of it, not the whole file: loading a 1 GB report with `json.load` can run the VM out of memory. Read it with `mmap` and decode only the section (`"abstractions"`, `"unusual_files"`, `"cleanup"`, …) you are comparing.
- On this VM a stage's time varies 10–30% between runs of the same code. Judge a change by `benchmarks/run.sh`'s counts and by the output, not by one run's timings. To time a change, add timers inside the stage and run both builds one after the other.
- To find repetition in the tests, run dotnet-metrics on itself with `--include-tests --exclude 'tests/DotnetMetrics.Tests/Fixtures/**'`: the fixtures are copies on purpose.

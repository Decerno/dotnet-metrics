# Reading list

One section per idea the tool uses, in the order the report presents them. Each says what dotnet-metrics computes, where, and what to read. Bracketed numbers point to [references.md](references.md).

## Complexity

**What the tool does.** `Cyclomatic` counts a function's independent paths: 1 plus its decision points. `Cognitive` scores how hard its control flow is to read: branches and loops cost more the deeper they nest, and a run of like logical operators costs 1. `Halstead` derives volume, difficulty and effort from counts of operators and operands. The language adapters decide what counts as a decision or an operator; their tables are in the module docs and the README.

**Read.**
- McCabe [1] for cyclomatic complexity. Section 2 is enough: the graph definition and why `decisions + 1` equals it for structured code.
- Campbell's white paper [2] for cognitive complexity. It is the specification the `Cognitive` module follows: the increment, nesting and "shorthand" rules. The TechDebt paper [3] is a two-page summary with an evaluation.
- Halstead [4] for the operator and operand measures. The book is out of print; the formulas are in any metrics textbook, and `Halstead.fs` lists the ones used.

## Maintainability index

**What the tool does.** `Maintainability` combines Halstead volume, cyclomatic complexity and lines of code into one number, rescaled to 0..100 as Visual Studio does, plus a separate comment term.

**Read.**
- Coleman, Ash, Lowther and Oman [6] for the formula and how it was fitted. Page 46 gives the four-metric polynomial.
- Microsoft's description [8] for the 0..100 rescaling and the bands the default thresholds follow.
- Welker [7] for a later look at what the index does and doesn't capture.
- Oman and Hagemeister [5] for where the approach began. It predates the polynomial.

**Difference from jolt-metrics.** The comment term is `50 sin(sqrt(2.46 perCM))`, as Coleman et al. [6] and Welker [7] give it. jolt-metrics uses `2.4`, a variant attributed to the SEI's 1997 technology guide, which we could not open to check. The comment term is reported apart from the index, and the queue judges the index without comments, so the queue is the same either way.

## Coupling and the call graph

**What the tool does.** `Coupling` counts per file what it depends on (efferent, Ce) and what depends on it (afferent, Ca), and instability `Ce / (Ce + Ca)`. `Calls` and `CallGraph` count, per function, fan-in, fan-out, and reach: how many functions depend on it at any distance. References resolve by name, since there is no semantic model.

**Read.**
- Martin's 1994 paper [9] for Ca, Ce and instability, in two pages. His book [10] places them among the package design principles.
- Henry and Kafura [11] for fan-in and fan-out as structure measures.

## Hotspots

**What the tool does.** `Hotspot` ranks files that are both complex and changing often, from `git log` churn and cyclomatic complexity.

**Read.** Tornhill [12], the chapters on hotspots. The second edition (2024) is current; the idea is the same in the first.

## Unusual changes and unusual files

**What the tool does.** `Entropy` treats source as a stream of words and measures the Shannon entropy of their frequencies. A commit whose entropy change is more than 3 standard deviations from the commits before it is unusual. A file whose words are unusually surprising, given the other files, is unusual too. Test files are left out, since their vocabulary of assertions and sample data would skew the production code's; with `--include-tests` they are scored against each other, and picked out among themselves.

**Read.** Torres, Baltes, Treude and Wagner [13], Sections 3 and 4. Note how the paper uses the 3-standard-deviation cut: to label a detected change a false positive when its z-score is at most 3, as part of its evaluation. dotnet-metrics uses the same cut as its detector.

What the paper adds that the tool doesn't use yet:
- Two kinds of entropy: textual, over tokens, and structural, over the edges of the syntax tree. dotnet-metrics measures words only, which is closest to textual entropy. The adapters already build syntax trees, so structural entropy is within reach.
- How entropy relates to the classic metrics, over 95 Java projects: weakly to moderately with size measures, and hardly at all with cyclomatic complexity (−0.05 to 0.32). Entropy measures something the complexity metrics don't, so it belongs next to them in the report rather than in place of any.
- How good detection is: over 60% precision, below the 75–80% the authors cite as what practitioners expect before adopting a tool. Treat unusual changes as leads to review, not findings.

## Near-duplicates

**What the tool does.** `Compression` measures how alike two definitions are by the normalized compression distance: compressing them together takes little more than compressing either alone when one is nearly a copy of the other. DEFLATE stands in for the ideal compressor. `MinHash` picks the pairs worth compressing, so not every pair is compared.

**Read.**
- Li, Chen, Li, Ma and Vitányi [14], Section VII, for the distance and its formula.
- Cilibrasi and Vitányi [15] for why a real compressor works as a stand-in, and the properties it needs.
- Broder [16] for MinHash: estimating set resemblance from small signatures.
- Li, Owen and Zhang [17] for one-permutation hashing, the variant `MinHash.fs` uses: one hash function, its range split into buckets.

**Read to go further.** The tool lists near-duplicate pairs. These measure where clones sit in a project, which the pairs could be summarized into.
- Hu, Yu, Wu, Hu and Cai [35] define Clone Density, Clone Distribution and Clone Entropy, how widely a project's clones are spread over its files, and study them over 5,006 Java projects. From where clones sit they derive nine clone patterns, each with a way to manage it.
- Hu et al. [36] measure clone groups along four entropies: of their variants, of how they spread, of how they relate, and of their syntax. They use the entropies, and a weighted sum of them, to classify and rank clone groups. It is a model for ordering the near-duplicates list by more than distance.

## Tests

**What the tool does.**
- `Inventory` lists every test a test attribute marks, with the name its runner gives it, its framework, traits, assertions and a hash of its text.
- `TestSimilarity` pairs tests that read alike, by the cosine of TF-IDF vectors over their words.
- `CallGraph.testLinks` links each test to the production functions it refers to, and lists the functions no test reaches.

**Read first.**
- Viggiato, Paas, Buzon and Bezemer [18] for finding similar tests from their text. The paper compares text embeddings, similarity measures and clustering on manual test cases. dotnet-metrics uses TF-IDF and cosine, a simpler stand-in that needs no model, on automated tests' code.
- Bayardo, Ma and Srikant [37] for finding every pair over a threshold without comparing all pairs: prefix filtering, which `TestSimilarity` uses.
- Gergely et al. [19] for test-to-code links, and how links read from source (static, as here) differ from links read from a run (dynamic, from coverage). It explains what the static links miss.
- Qusef et al. [20] for a static approach that goes further than names: slicing from the assertions, and conceptual coupling between test and code.

**Read to go further.** These describe what the tool doesn't do yet.
- Vangala, Czerwonka and Talluri [21] compare tests by what they execute: shared coverage, and whether they take branches in the same proportions. That needs a coverage run per test, which this tool, reading source only, doesn't do. It is the signal to pair with `TestSimilarity` before calling two tests redundant.
- Shi et al. [22] show how to judge a test suite reduction: replay real failed builds and count the failures the reduced suite would have missed. It is the check to run before removing tests that the similarity list flags.
- Shi et al. [23] and Shi's dissertation [24] on the trade-off between a smaller suite and what it still detects.
- Yoo and Harman [25], the survey of minimizing, selecting and prioritizing regression tests. Read it to place any of the above.

## Lint rules and test quality

**What the tool does.** Beside the metrics, the language adapters flag code with a simpler or safer form, and the inventory flags tests that check less than they seem to: swapped expected and actual values, assertions on a literal `true`, empty tests, tests skipped without a reason, tests that sleep.

**Read.** The rule documentation of philips-software/roslyn-analyzers [Tools](references.md#tools), where several of these rules come from. Each rule's page gives the case it catches and the reasoning. Their analyzers use Roslyn's semantic model and cover C# only; dotnet-metrics re-implements the ideas from syntax, so a check that needs a type, such as whether a name is a constant, is left out.

## Background

Context on large test suites; only the flaky-test survey bears on what the tool computes.

- Memon et al. [26] on running tests at Google scale.
- Machalica et al. [27] on choosing tests to run per change from history. That is test selection, a different problem from redundancy.
- Parry et al. [28], the survey of flaky tests. The tool now reads test run history (`.trx`): a test that fails in some runs and passes in others is where to start.

## Ontology

Not used in the tool. Read before naming new concepts in the report, so the names match the field's.

- Souza, Falbo and Vijaykumar, ROoST [29] and its construction [30]: a reference ontology of testing terms.
- Tebes et al. [31], [32]: a review of testing ontologies, and a top-domain one.
- Schieferdecker [33]: a taxonomy for AI-augmented testing.
- Hasnain et al. [34]: ontologies in regression testing.

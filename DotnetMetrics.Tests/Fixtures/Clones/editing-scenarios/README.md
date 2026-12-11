# Editing scenarios

The sixteen copy-and-edit scenarios of Figure 2 in Chanchal K. Roy, James R.
Cordy and Rainer Koschke, "Comparison and evaluation of code clone detection
techniques and tools: A qualitative approach", *Science of Computer
Programming* 74(7):470–495, 2009,
[doi:10.1016/j.scico.2009.02.007](https://doi.org/10.1016/j.scico.2009.02.007)
([author PDF](https://research.cs.queensu.ca/home/cordy/Papers/RCK_SCP_Clones.pdf)).

The paper gives them in C on one function, `sumProd`. These are ports to C#,
Visual Basic and F#, one file per scenario beside `Original`. Each makes the
paper's edit in the language's own idiom:

- In VB and F#, the S1(c) layout change splits the call over two lines, since
  neither language has braces to move.
- In F#, S2(c) changes `float` to `decimal`, which also changes the
  conversions in the loop.

An ideal detector pairs every scenario with the original.
`CloneBaselineTests.fs` records which ones dotnet-metrics pairs, with the
default window of 20 tokens and with `clones.window-tokens` set to 12; the last
columns are the 4-line windows clone detection used before:

| Scenario | Edit | C# | VB | F# | C#, 12 | VB, 12 | F#, 12 | C#, 4 lines | VB, 4 lines | F#, 4 lines |
|---|---|---|---|---|---|---|---|---|---|---|
| S1(a) | whitespace | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S1(b) | comments | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S1(c) | layout | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | – | ✓ | ✓ |
| S2(a) | systematic renaming | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S2(b) | non-systematic renaming | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S2(c) | types and literals | ✓ | ✓ | – | ✓ | ✓ | – | ✓ | ✓ | – |
| S2(d) | parameters replaced by expressions | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | – | – | – |
| S3(a) | small insertion within a line | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S3(b) | small deletion within a line | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S3(c) | lines inserted | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| S3(d) | lines deleted | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | – | – |
| S3(e) | whole lines changed | ✓ | – | – | ✓ | ✓ | ✓ | – | – | – |
| S4(a) | independent declarations reordered | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | – |
| S4(b) | independent statements reordered | ✓ | – | – | ✓ | ✓ | ✓ | – | – | – |
| S4(c) | dependent statements reordered | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | – | – |
| S4(d) | control statement replaced | – | – | – | ✓ | ✓ | ✓ | – | – | – |

The function is short: 45 body tokens in C#, 37 in VB and 32 in F#. Clone
detection needs 6 shared windows in C#, 5 in VB and 3 in F# (each the most that
keeps every scenario the table marks), and a fifth of the original's windows shared,
so an edit in the middle leaves enough unchanged only where the tokens either
side of it make a window. Larger windows lose the VB and F# scenarios first: at
24 tokens VB finds 8. Windows are made of tokens, so layout (S1(c)) no longer
matters, and locals are numbered within each window, so renaming (S2(a), S2(b))
doesn't either. Literals are kept, so S2(c) is found only where enough tokens
are left untouched. Type-4 edits, which reorder code or replace control
statements, are found only where the reordered statements leave a long enough
run on one side.

Near-duplicate detection, which compares whole definitions by compression
distance, pairs all sixteen in C# and F#, and all but S3(d) in VB. It compares
only definitions of at least `duplicates.min-tokens` tokens, 40 by default, and
`min-tokens-fsharp`, 30, in F#: the original takes 51 tokens in C#, 42 in VB and
38 in F#, and the VB copy in S3(d) 37. At 40 for every language, F# would find
none.

A window of 12 finds all 16 in C# and VB and 15 in F#, but two windows of 12
are only 13 tokens in a row, about two statements.

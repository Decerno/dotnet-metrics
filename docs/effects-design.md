# Effects: one vocabulary for three languages

Status: VB is told this way (`Acts.fs`). C# and F# still tell the builder themselves.

## The problem

`Effects.commutes` decides whether two statements can trade places. C# and F# tell the term builder what their code does through a dozen calls (`Tell`, `Conduct`, `Exit`, `Contain`, `RunsLater`, …) that must come at the right node and in the right order. What those calls add up to, such as "a method of `this`'s may change `this`", is written out in both.

VB told the builder only which locals it names. An untold node counts as `Plain`, so a VB call looked as if it changed nothing and never threw.

## The idea

A front end says what a node does as a value, a list of acts. One shared function (`consequenceOf`) says what each act comes to, and `tell` makes the builder calls in the right order. Each front end keeps its own walk, labels and term flags.

## The types

See `Acts.fs`. `Use` says what the code around an expression does with it, `Meaning` what a name stands for, `Act` what a node's own code does, and `Boundary` which of its children's exits it holds back.

C# and F# will add what only they need: a local function and what it captures, a name that hides an earlier one, and boundaries for blocks no jump enters and for F# blocks that give a value.

`tell` takes the building of the children as a function, so a front end can't contain exits too early or forget to.

What this buys:

- **Each rule is written once**, in a match without a wildcard: a new act fails the build until `tell` handles it.
- **Forgetting is safe.** A kind no one has listed is `Unknown`: it may change what it is handed and the instance, and may throw. That doesn't cover a forgotten label or lambda, so a test goes through every statement and expression kind of Roslyn's and names those left `Unknown`: XML literals, in VB.
- **Use flows down in VB, and later in C#.** A parent says how it uses each child. Today C# climbs from each name to find out.

It does not simplify F#'s own analysis. Most of the sets F# fills beforehand say where an expression stands or what a function keeps, which no `Use` can tell. Only the telling moves.

## VB

What VB does here was checked by compiling and running it, except for the `AddressOf` row.

| VB | Told as |
|---|---|
| `x = Total`, `F(1)` | `Calls OfInstance`, unless the file or its types say it is no method |
| `a = reader.ReadLine` | `Calls OfOperand`, unless the types say it is a field or property |
| `Save(x)`, `Up(o.Total)` | `Assigned`, unless the types say it is by value: the call doesn't show `ByRef`, and a property is written back. Late binding writes back too |
| `Up((x))` | `x` keeps its value, but the call may change its object |
| `F = 1` in function `F` | assigns the local that holds the result |
| `.Total`, `?.Total`, `.@id` in a `With` | names what the target names, and the `With`'s own `Unnamed` value |
| `Static c` | a `Member`, since it outlives the call |
| `For idx = 0 To 3` | assigns `idx` if that is already a local or a field, else declares it |
| `Mid(…) =`, `ReDim`, `Erase` | the target is `Assigned`. `Mid`, `ReDim` and `Dim a(n)` also `Checks` |
| `p.Tally`, `Counter` of a module | a shared member is one place, `Foreign` outside its own type, however it is reached. Through an instance, as `p.Tally` is, only the types tell it from a field |
| a `WithEvents` field | the `Instance`, as its methods handle what the field raises |
| `_Area` of `Property Area As Size` | the property itself: VB has one value under both names |
| `From …`, `Aggregate …` | `Runs` and `Defers`. An `Aggregate` may run where it stands, and throw there, or give a sequence that runs later |
| `AddressOf M`, `AddressOf o.M` | a `Method`, `HandedOn`; `o` may change whenever the delegate is called |
| a label in an `If` or a loop | `Lands`, and every block is `Open`: a `GoTo` may jump into one |
| `On Error`, `Resume` | every statement of the body `Lands`, so none trades places |

The locals of a block end with the made-up `Block` node that VB's walk already adds, not with the `Try` or `If` around it, whose `Catch` and `Else` don't see them.

C# and VB share the lookup of what a name stands for (`Roslyn.namedIn`), which reads Roslyn's symbols of the file alone. What VB can't tell from the file counts as a call: `Console.WriteLine(x)` may change the instance, as `Console` could be a function.

With `--semantic` the compiler tells what each name stands for (`Meant`): a field or property and whose it is, a method, a type or namespace, or an element taken by parentheses. Then `o.Total` and `items(0)` are no calls. A definition the compiler read asks it alone, and a name it has no answer for, such as one bound late, may still be a method. One in an `#If` branch that no project compiles goes by its file. Mixing in the file's own answers would give one type two names, as the file doesn't know its project's root namespace.

VB follows C#'s assumptions: overflow, implicit conversions and property reads are taken not to throw.

## Steps

Each step is a PR of its own.

1. **VB**, from the file alone. Done.
2. **VB with `--semantic`.** Done.
3. **C# moves over.** First a fix of its own: an `out` or assigned name the file can't place is taken for a method handed on today, which it can't be. Another: `Action f = o.Save;` doesn't tell that `f()` may change `o`. Then the move, with the same effects for every statement of the code compared.
4. **F# moves over**, compared the same way. The tests alone don't catch everything: four parts of today's F# telling can be switched off with every effects test still passing.

# State and optics

## State-threaded repository

Thread repository updates through an immutable value. This pattern appears in the [Godot playground repository](https://github.com/ZeromaXHe/ZeromaX-s-Playground/blob/bd3ffa4c800ed96253682c6abdc4a8b3765fc159/MainGame/FrontEndToolFS/HexGlobal/Repository.fs#L22-L65).

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Data

type Repo = { Items: Map<int, string>; NextId: int }
let insert name : State<Repo, int> = monad {
    let! state = get
    let id = state.NextId
    do! put { Items = Map.add id name state.Items; NextId = id + 1 }
    return id }
let find id : State<Repo, string option> = monad {
    let! state = get
    return Map.tryFind id state.Items }
let rename id name : State<Repo, unit> = monad {
    let! state = get
    do! put { state with Items = if Map.containsKey id state.Items then Map.add id name state.Items else state.Items } }
let program: State<Repo, int * int * string option> = monad {
    let! a = insert "north"
    let! b = insert "south"
    do! rename a "north-updated"
    let! missing = find 99
    return a, b, missing }
let initial = { Items = Map.empty; NextId = 10 }
let value, finalState = State.run program initial
printfn "value=%A;next=%d;items=%A" value finalState.NextId (Map.toList finalState.Items)
// expect: value=(10, 11, None);next=12;items=[(10, "north-updated"); (11, "south")]
printfn "initial=%A" (Map.toList initial.Items, initial.NextId)
// expect: initial=([], 10)
```

The explicit `State.run` is the boundary. This gives state threading, not
transactions or thread safety; direct record-returning functions can be simpler.

## Optics over language data

Compose lenses to update and inspect a field nested inside language data. The pattern appears in [LABS lens definitions](https://github.com/labs-lang/labs/blob/482cf8f22db96eab844cab5677eda6b9ad7b8680/LabsParser/Types.fs#L89-L105) and [their callers](https://github.com/labs-lang/labs/blob/482cf8f22db96eab844cab5677eda6b9ad7b8680/Frontend/SymbolTable.fs#L1-L80).

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Lens

type Predicate = { Name: string; Negated: bool }
type Property = { Predicate: Predicate; SourceLine: int }
let inline _predicate f p = f p.Predicate <&> fun x -> { p with Predicate = x }
let inline _name      f p = f p.Name      <&> fun x -> { p with Name      = x }
let inline _negated   f p = f p.Negated   <&> fun x -> { p with Negated   = x }
let original = { Predicate = { Name = "ready"; Negated = false }; SourceLine = 7 }
let renamed = over (_predicate << _name) String.toUpper original
let replaced = setl _predicate { Name = "done"; Negated = true } original
let viewed = view (_predicate << _name) original
let repeated = original |> setl _predicate original.Predicate |> setl _predicate original.Predicate
printfn "optics=%s;%s;%b;sibling=%d" viewed renamed.Predicate.Name renamed.Predicate.Negated replaced.SourceLine
// expect: optics=ready;READY;false;sibling=7
printfn "laws=%b;%b" (view _predicate (setl _predicate replaced.Predicate original) = replaced.Predicate) (repeated = original)
// expect: laws=true;true
```

These finite get/set and repeated-set checks are regression evidence, not a law proof.

### Lens conventions

Lens names start with an underscore: tuple lenses `_1`, `_2`, `_3`; the option prism `_Some`. Write your own by hand as `f field <&> fun x -> { record with Field = x }`, following the [F#+ lens guide](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/docsrc/content/lens.fsx#L105-L119). `lens getter setter` builds the same optic when a getter and setter already exist. Read with `view`, replace with `setl`, and transform with `over`. Read an optional path through a prism with `preview`, not with a total-lens `view`.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Lens
let read: int = view _1 (1, "a")
let updated: int * string = setl _1 3 (1, "a")
let incremented: int * string = over _1 ((+) 1) (1, "a")
let optional: int option = preview _Some (Some 4)
```

### Composition and operators

Compose with `<<`, outermost first: `_1 << _2` focuses the second component of the first. Aether writes the same path as `fst_ >-> snd_`, with the arrow pointing right; porting that arrow as `>>` can compile, for example on nested tuples with the generic `_1` and `_2`, and then focuses the wrong thing (`_1 >> _2` is `_2 << _1`). Keep the operand order and use `<<`.

The operators need `open FSharpPlus.Lens`. Read operators put the source on the left: `source ^. lens` is `view`, `source ^? prism` is `preview`, `source ^.. fold` is `toListOf`. Write operators put the lens on the left and return a function of the source: `lens .-> value` is `setl`, `lens %-> f` is `over`.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Lens
let pairs: (int * int) * (int * int) = ((1, 2), (3, 4))
let outsideIn: int = pairs ^. (_1 << _2)
let reversed: int = pairs ^. (_1 >> _2)
let swapped: int = pairs ^. (_2 << _1)
let replaced: (int * int) * (int * int) = pairs |> (_1 << _2) .-> 20
let bumped: (int * int) * (int * int) = pairs |> (_1 << _2) %-> (+) 1
let present: int option = Some 4 ^? _Some
let absent: int option = (None: int option) ^? _Some
let listed: int list = (1, 2) ^.. both
printfn "outsideIn=%d;reversed=%d;swapped=%d;view=%b" outsideIn reversed swapped (outsideIn = view (_1 << _2) pairs)
// expect: outsideIn=2;reversed=3;swapped=3;view=true
printfn "setl=%A;over=%A" replaced bumped
// expect: setl=((1, 20), (3, 4));over=((1, 3), (3, 4))
printfn "preview=%A;%A;toListOf=%A" present absent listed
// expect: preview=Some 4;None;toListOf=[1; 2]
```

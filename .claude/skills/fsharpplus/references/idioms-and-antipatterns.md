# Idioms and antipatterns

## F#+ style in every file

Once this skill is loaded, its style applies to every F# file in the project, not only files that already open FSharpPlus. Use generic `map`, `|>>`, `<!>`/`<*>`, `>=>`, `traverse`, `<|>`, `intercalate`, `exists` and `ofSeq` even on known types such as `list` or `option`, as upstream docs and tests do, and add `open FSharpPlus` to a file where it removes ceremony. This is this skill's rule, not upstream's: the [developer guide](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/DEVELOPER_GUIDE.md#L7) calls F#+ "non opinionated" and leaves usage conventions to each team.

Use one spelling for each operation that has a generic F#+ form with the same semantics on that type, and make it the F#+ one throughout: `o <|> fallback`, not also `Option.orElse fallback o`; `intercalate ", " xs`, not also `String.concat ", " xs`; `xs >>= f` on a list, not also `List.collect f xs`; `map f xs` on a list, not also `List.map f xs`; `exists p o`, not also `Option.exists p o`. Each pair below gives the same value, so the choice is style. Module functions with no generic counterpart, such as `Option.defaultValue`, `Option.toResultWith`, `Map.tryFind` and `String.contains`, stay qualified.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
let generic: int list = map ((+) 1) [1; 2]
let concrete: int list = List.map ((+) 1) [1; 2]
printfn "%b" (generic = concrete)
// expect: true
let found: string option = None
let words: string list = ["a"; "b"]
let fallback: string option = found <|> Some "default"
let joined: string = intercalate ", " words
let doubled: string list = words >>= fun w -> [w; w]
printfn "%b %b %b" (fallback = Option.orElse (Some "default") found) (joined = String.concat ", " words) (doubled = List.collect (fun w -> [w; w]) words)
// expect: true true true
let long: bool = exists (fun w -> String.length w > 3) (Some "abcd")
printfn "%b" (long = Option.exists (fun w -> String.length w > 3) (Some "abcd"))
// expect: true
```

A concrete function fixes the type, so its mistakes read as ordinary type errors, while generic dispatch can fail as a longer overload error. That is a reason to annotate (SKILL.md rule 5 and `srtp-errors.md`), not to switch spelling.

### Exceptions that override style

Style yields to semantics, inference, compile time, the repository's written rules, built-in `async`/`task` and other libraries' builders and operators, measured hot paths, and .NET interop.

- Semantics. Generic `map2`, `zapp` and `(<.>)` accumulate Result errors where `Result.map2` keeps the first ([operations that accumulate](validation-and-custom-types.md#operations-that-accumulate)). On `list`, `<*>` is cartesian and `<.>` zips. `tryParse` accepts `"1,000"` as an `int`, so keep `System.Int32.TryParse` where such input must be rejected (see `generic-functions.md`). `pur` on `list` is infinite. `Seq.map` over a list is lazy and returns `seq`, while generic `map` keeps the collection type and runs at once on a list. On `Map` and `Dictionary`, generic `map` maps the values ([Functor.fs](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/src/FSharpPlus/Control/Functor.fs#L105-L106); the [developer guide](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/DEVELOPER_GUIDE.md#L21) calls it `mapValues` for dictionaries). `string x` is culture-invariant and gives `""` for `null`; `x.ToString ()` uses the current culture and throws on `null`. Choose by the result you need.
- Inference. SKILL.md rule 5 and `srtp-errors.md` still apply: annotate the binding when generic resolution stalls.
- Compile time. The compiler resolves every generic call's overloads where it is used, so a file of many generic calls builds slower and infers less. Where that cost shows, `List.map`, `String.concat` and the other module functions are fine beside F#+, even in a file that opens FSharpPlus for one function such as `Map.unionWith`. Don't rewrite such a file's module calls to the generic spelling to follow the one-spelling rule.
- The repository's own written rules (its AGENTS.md or CLAUDE.md).
- Built-in builders. Keep the builder the code already uses for `Async` and `Task`, and prefer `task { }` for `Task`. Use `monad` or `monad'` there only for code generic over the monad or inside transformer stacks. On `Task`, `monad'` does not bind a non-generic `Task` or a `ValueTask<_>`, throws an exception raised before the first bind at the call site instead of faulting the task, and does not run a `with` handler for a canceled task (it returns the canceled task, as [`Task.tryWith`](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/src/FSharpPlus/Extensions/Task.fs#L356-L373) does). If the codebase uses another library's builder, such as a specialized `result` builder, keep it; migrating is a separate task the user must ask for.
- Other libraries' operators. Opening `FSharpPlus` in a file that also opens another library defining the same operator names (for example `>=>`, `<|>` or `>>=`) changes which definition wins: the later `open` supplies the name. Do not add the open where that would change existing code; see [fixing ambiguity](namespaces-and-shadowing.md#fixing-ambiguity). Fleece is one such library: keep `open FSharpPlus` out of files that define Fleece codecs or `ToJson`/`OfJson`, which build 2–4× slower with it on net7.0 and later (fsprojects/Fleece#146), and put a decoder that needs F#+ in a module of its own that opens it.
- Measured hot paths. Loops and mutable state kept for performance or stack depth stay; a generic SRTP call is not a reason to rewrite them. Nor is a `match d.TryGetValue k with` in a tight loop: `Option.ofPair` allocates an option for each lookup.
- .NET interop. Roslyn, FCS and BCL overloads may need annotations or parenthesised tupled arguments; keep them.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open System.Globalization
let missing: obj = null
let converted: string = string missing
let thrown: string =
    try missing.ToString () with :? System.NullReferenceException -> "NullReferenceException"
printfn "string=%A;ToString=%s" converted thrown
// expect: string="";ToString=NullReferenceException
let mutable visits = 0
let numbers: int list = [1; 2; 3]
let lazyCopy: seq<int> = Seq.map (fun x -> visits <- visits + 1; x) numbers
let seqVisits = visits
let eagerCopy: int list = map (fun x -> visits <- visits + 1; x) numbers
let prices: Map<string, int> = map ((*) 10) (Map ["pen", 2])
printfn "seq=%d;map=%d;prices=%A" seqVisits visits prices
// expect: seq=0;map=3;prices=map [("pen", 20)]
CultureInfo.CurrentCulture <- CultureInfo "de-DE"
printfn "invariant=%s;current=%s" (string 1.5) ((1.5).ToString ())
// expect: invariant=1.5;current=1,5
```

`monad'` cannot bind a non-generic `Task`:

**Intentionally failing:**

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open System.Threading.Tasks
let paused: Task<int> = monad' {
    do! Task.Delay 1
    return 1 }
```

Captured text:

```text
error FS0071: Type constraint mismatch when applying the default type 'Task<int>' for a type inference variable. No overloads match for method 'op_GreaterGreaterEquals'.
Known return type: Task<int>
```

The built-in builder binds it:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open System.Threading.Tasks
let paused: Task<int> = task {
    do! Task.Delay 1
    return 1 }
printfn "task=%d" paused.Result
// expect: task=1
```

## Layout and ceremony

Upstream's [developer guide](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/DEVELOPER_GUIDE.md#L9-L10), written for contributors to F#+ itself, asks them to copy existing style, prefer spaces to parentheses, avoid unnecessary parentheses and pipes without mixing the two, and follow FSharp.Core in writing `'T`, not `'a`. It also allows relaxing conventions to align code. The rules below are this skill's own, for application code, and extend those points. Instance members in `extending-types.md` annotate every parameter and return on purpose, because the dispatcher matches their shapes.

Remove this ceremony:

- A pipe inside parentheses. If the piped value is the outer function's last argument, pipe the whole expression: `xs |> map f |> ofSeq`, not `ofSeq (xs |> map f)`. Otherwise nest: `Map.add key (map f xs) m`, not `Map.add key (xs |> map f) m`.
- Keep `f (xs |> map _.P) other` only when the mapping reads a member (`_.P`, F# 8, or `fun x -> x.P`). F# checks the lambda before `xs`, so it cannot use the type of `xs`. With a non-record member, as in `map _.Length words`, that fails with FS0072; when more than one record has the field, it resolves to the last declared one (first block below). The pipe fixes this only when the type of `xs` is already known: an unannotated parameter, as in `let names docs = docs |> map _.Name`, still generalises to the last record (second block). Annotating the lambda parameter (`fun (d: Doc) -> d.Name`) also works; ascribing the argument (`(docs: Doc list)`) or the return type does not. The third block shows the working forms.
- A `match` that one function replaces. `match o with Some x -> p x | None -> false` is `exists p o`; a `match` on a bool is `if`. When the fallback is already a value, `| Some h -> Some h | None -> other` is `o <|> other` and `| Some x -> x | None -> d` is `Option.defaultValue d o`. Both evaluate the fallback even when `o` is `Some`, so for a computation use `Option.orElseWith` or `Option.defaultWith`, or keep the `match`.
- Annotations inference does not need: on local lets, lambda parameters, and private helpers whose callers fix the type. Remove one only if the build stays free of errors and of FS0064 ("less generic than indicated", only a warning upstream). Keep annotations at public boundaries, on top-level bindings (this skill's examples annotate those to state the type they check), on any binding that fixes an SRTP call (SKILL.md rule 5), and where .NET overload resolution needs them.
- Wrappers that only rename (`let toNames xs = map name xs` used once), and helpers duplicated across files. Call the function directly; move a shared helper to one module, which may need a compile-order change in the `.fsproj`.
- Parentheses a space replaces: `name.Split '.'`, not `name.Split('.')`, except where a member access or indexer follows (`path.Split('.')[0]`, `s.Trim().Length`); `xs[i]` (F# 6 or later), not `xs.[i]`; a space before parenthesised and unit arguments (`ResizeArray<string> ()`, `trace.Clear ()`).
- `'a`, `'b` in signatures you write; use `'T`, `'U`, as FSharp.Core and F#+ do.
- A computation expression that one function replaces. A block that only rebinds and returns (`let! x = o` then `return x`, or a lone `return! o`) is `o`; one bind then a pure return is `map`: `monad' { let! x = o in return x + 1 }` is `map ((+) 1) o`; one dependent step is `o >>= f`. A lone `return 5` is `result 5`, not `5`.
- A lambda that only forwards its argument to a let-bound F# function: `map (fun w -> String.length w)` is `map String.length`. An overloaded .NET method may need the value first either way: `strs |> iter Console.WriteLine` compiles, while `iter Console.WriteLine strs` and `iter (fun s -> Console.WriteLine s) strs` fail with FS0041.

A style refactor is done when every changed file has been checked against each item in this list and the project still builds with no errors and no new FS0064 warnings.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
let words: string list = ["alpha"; "be"; "gamma"]
let path: string = "src.app.main"
let found: string option = None
let nestedPipe: Set<int> = ofSeq (words |> map String.length)
let pipeline: Set<int> = words |> map String.length |> ofSeq
let matchExists: bool = match found with Some s -> String.length s > 3 | None -> false
let anyLong: bool = exists (fun s -> String.length s > 3) found
let matchSome: string option = match found with Some s -> Some s | None -> Some "main"
let orElse: string option = found <|> Some "main"
let splitParens: string array = path.Split('.')
let split: string array = path.Split '.'
let last: string = split[split.Length - 1]
let first: string = path.Split('.')[0]
let builder: string option = monad' {
    let! s = orElse
    return s }
let mappedBuilder: int option = monad' {
    let! s = orElse
    return String.length s }
let forwarding: int list = map (fun w -> String.length w) words
let direct: int list = map String.length words
printfn "%b %b %b %b %b %b %b" (nestedPipe = pipeline) (matchExists = anyLong) (matchSome = orElse) (splitParens = split) (builder = orElse) (mappedBuilder = map String.length orElse) (forwarding = direct)
// expect: true true true true true true true
printfn "%A %A %s %s" pipeline orElse first last
// expect: set [2; 5] Some "main" src main
```

`<|>` and `Option.defaultValue` evaluate their fallback; `Option.orElseWith` and the `match` do not:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
let mutable lookups = 0
let lookupDefault () : string option =
    lookups <- lookups + 1
    Some "default"
let cached: string option = Some "cached"
let eager: string option = cached <|> lookupDefault ()
let eagerLookups = lookups
let deferred: string option = Option.orElseWith lookupDefault cached
let matched: string option = match cached with Some h -> Some h | None -> lookupDefault ()
printfn "values=%A;%A;%A;lookups=%d;%d" eager deferred matched eagerLookups lookups
// expect: values=Some "cached";Some "cached";Some "cached";lookups=1;1
```

Signatures use `'T` and `'U`, and only the public boundary is annotated:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
let pairWith (key: 'T) (values: 'U list) : ('T * 'U) list = map (fun value -> key, value) values
let totalLength (words: string list) : int =
    let lengths = map String.length words
    sum lengths
printfn "%A %d" (pairWith "k" [1; 2]) (totalLength ["ab"; "cde"])
// expect: [("k", 1); ("k", 2)] 5
```

Here `_.Name` is checked before `docs`, so it binds to `Dir`, the last record with that field:

**Intentionally failing:**

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
type Doc = { Name: string; Pages: int }
type Dir = { Name: string; Count: int }
let docs: Doc list = [{ Name = "intro"; Pages = 3 }; { Name = "usage"; Pages = 5 }]
let names: string = intercalate ", " (map _.Name docs)
```

Captured text:

```text
error FS0071: Type constraint mismatch when applying the default type 'string seq' for a type inference variable. No overloads match for method 'Map'.
Known return type: string seq
Known type parameters: < Doc list * (Dir -> string) , Control.Map >
```

Piping an unannotated parameter does not help, because `docs` has no type yet:

**Intentionally failing:**

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
type Doc = { Name: string; Pages: int }
type Dir = { Name: string; Count: int }
let namesOf docs = docs |> map _.Name
let docs: Doc list = [{ Name = "intro"; Pages = 3 }]
let names: string list = namesOf docs
```

Captured text:

```text
error FS0001: No overloads match for method 'Map'.
```

The working forms: pipe the whole expression when the value is the last argument; keep the inner pipe when it is not, as in `Map.add`; or annotate the lambda parameter:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
type Doc = { Name: string; Pages: int }
type Dir = { Name: string; Count: int }
let docs: Doc list = [{ Name = "intro"; Pages = 3 }; { Name = "usage"; Pages = 5 }]
let names: string = docs |> map _.Name |> intercalate ", "
let index: Map<string, string list> = Map.add "docs" (docs |> map _.Name) Map.empty
let annotated: string = intercalate ", " (map (fun (d: Doc) -> d.Name) docs)
printfn "%s %A %b" names index (annotated = names)
// expect: intro, usage map [("docs", ["intro"; "usage"])] true
```

This is not ceremony, so do not "simplify" it: the exceptions above, annotations at public and SRTP boundaries, and vertical alignment or `function` in pipelines, both fine where the surrounding code uses them. Those last two are upstream habit, as in [`Free.run >> function` and `Console.ReadLine ()`](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/docsrc/content/type-free.fsx#L56-L58); so is [`string<float>` as an encoder](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/tests/FSharpPlus.Tests/General.fs#L1323).

### Long point-free chains

Short point-free compositions such as `tryParse >=> positive` or `Map.tryFind key >> Option.toResultWith error` read well (see the [optional actions](application-workflows.md#optional-code-actions) and [codec](codecs-and-composed-effects.md#codec-pattern) recipes). Long point-free chains of generic operators are idiomatic too, but they hide intermediate types, so an overload error can be hard to locate. When one fails, name the stages and annotate their boundaries until the error points at one step.

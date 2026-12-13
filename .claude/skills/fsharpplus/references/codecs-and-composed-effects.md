# Codecs and composed effects

## Codec pattern

Compose an in-memory decoder and encoder from reusable effects. The pattern appears in [Fleece's Encoder, Decoder, and Codec definitions](https://github.com/fsprojects/Fleece/blob/9e1adf600f2ac01ade12fdb87e64c5eb3c32c296/src/Fleece/Fleece.fs#L113-L123). This is neither a Fleece API tutorial nor a compatible replacement.

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Data

type Wire = Map<string, string>
type Person = { Name: string; Age: int }
type Decoder<'T> = ReaderT<Wire, Result<'T, string>>
type Encoder<'T> = 'T -> Const<Wire, unit>
let field key : Decoder<string> = ReaderT (Map.tryFind key >> Option.toResultWith ("missing " + key))
let ageField: Decoder<int> = monad {
    let! text = field "age"
    match tryParse text with
    | Some age -> return age
    | None -> return! throw "invalid age" }
let decode: Decoder<Person> = monad {
    let! name = field "name"
    let! age = ageField
    return { Name = name; Age = age } }
let encode: Encoder<Person> = fun p -> Const (Map ["name", p.Name; "age", string p.Age])
let runDecode wire = ReaderT.run decode wire
let runEncode value = Const.run (encode value)
let person = { Name = "Mina"; Age = 42 }
let valid = runDecode (runEncode person)
let missing = runDecode (Map ["age", "42"])
let invalid = runDecode (Map ["name", "Mina"; "age", "old"])
let lenient = runDecode (Map ["name", "Mina"; "age", "1,000"])
printfn "decode=%A;%A;%A;%A" (map (fun p -> p.Name, p.Age) valid) missing invalid (Map.count (runEncode person))
// expect: decode=Ok ("Mina", 42);Error "missing name";Error "invalid age";2
printfn "encoded=%A;roundtrip=%b" (Map.toList (runEncode person)) (valid = Ok person)
// expect: encoded=[("age", "42"); ("name", "Mina")];roundtrip=true
printfn "lenient=%A" (map (fun p -> p.Age) lenient)
// expect: lenient=Ok 1000
```

`field` is point-free: `Map.tryFind key >> Option.toResultWith ...` is the
reader body, as in
[upstream's `StringCodec` test](https://github.com/fsprojects/FSharpPlus/blob/d1643d2ac9346c6b2e6bf52765a0648177b5ed9e/tests/FSharpPlus.Tests/General.fs#L1323).
Generic `throw` fails the decoder without naming the stack; it lifts the error
through `ReaderT` into `Result`. `tryParse` accepts more than
`System.Int32.TryParse`, so `"1,000"` decodes as 1000; keep `Int32.TryParse`
when existing data must reject such input. The decoder and encoder are both
exercised and round-tripped. Use this shape where the codebase already composes
effects this way; a plain pair of functions is enough until it does.

## Asynchronous optional routing

Route asynchronous optional handlers with ordered fallback and an explicit execution boundary. The pattern appears in the [FSharpPlus.AspNetCore adapter](https://github.com/fsprojects/FSharpPlus.AspNetCore/blob/04b39a9b370871c853fd46a02e9fcb5a01964e04/src/FSharpPlus.AspNetCore.Suave/Library.fs#L14-L37).

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
open FSharpPlus
open FSharpPlus.Data

type Request = { Path: string }
type Handler = Request -> OptionT<Async<string option>>
let trace = ResizeArray<string> ()
let route path response : Handler = fun request -> OptionT (async {
    trace.Add ("check:" + path)
    if request.Path = path then
        trace.Add ("run:" + path)
        return Some response
    else
        return None })
let choose (handlers: Handler list) : Handler = fun request ->
    handlers |> map (fun handler -> handler request) |> choice
let execute handler request = handler request |> OptionT.run |> Async.RunSynchronously
let selected = execute (choose [route "/first" "one"; route "/second" "two"]) { Path = "/second" }
let selectedTrace: string list = toList trace
trace.Clear ()
let unmatched = execute (choose [route "/first" "one"; route "/second" "two"]) { Path = "/none" }
let unmatchedTrace: string list = toList trace
printfn "routing=%A;%A" selected unmatched
// expect: routing=Some "two";None
printfn "traces=%A;%A" selectedTrace unmatchedTrace
// expect: traces=["check:/first"; "check:/second"; "run:/second"];["check:/first"; "check:/second"]
```

Construction does not run the `async`; `OptionT.run` plus
`Async.RunSynchronously` is the explicit boundary. A rejected branch never logs
`run`, fallback executes once, and all-unmatched is `None`. Use this shape where
the codebase already composes effects this way; do not introduce a transformer
stack for one or two routes. See [transformers](computation-expressions.md#transformers).

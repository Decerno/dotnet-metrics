# Pitfalls

## Slow builds after opening FSharpPlus

F# prefers let-bound operators over static members, and `open FSharpPlus` brings in generic `<!>`, `<*>` and `<|>` that take over Fleece's own. Codec definitions then resolve through F#+'s much wider overload sets, and since the compiler's net7.0 change for static abstract members, SRTP-heavy code builds 2–4× slower (fsprojects/Fleece#146, closed with this workaround). Keep `open FSharpPlus` out of files that define codecs or `ToJson`/`OfJson`; qualify the odd F#+ function there instead (`FSharpPlus.Operators.tuple2`). A decoder that needs `<.>` to gather every error can live in its own file or module.

## FS0071: default type 'IEncoding'

```
error FS0071: Type constraint mismatch when applying the default type 'IEncoding' for a type inference variable. No overloads match for method 'GetCodec'.
```

followed by every `GetCodec` overload. Some value's encoding or decoded type was left open: `match ofJsonText text with | Ok (JObject o) -> ...`, or `let e = jobj [ ... ]`. A pattern doesn't fix the type. Annotate it: `(ofJsonText text: ParseResult<Encoding>)`, `let e: Encoding = jobj [ ... ]`, `(JNull: Encoding)`.

## Only the first error

`codec { let! ... and! ... }` reads like an applicative, but decoding through it, like `<*>` and `monad`, stops at the first failing field. Use `<.>` where every problem must be reported (`encoding-and-decoding.md`).

## Outdated documentation

The guides in the repository's `docsrc` (and much of the README) were written for 0.7–0.9 and System.Json: `#r` paths to local builds, `JsonObjCodec` members, `jfield`/`withFields`, `parseJson`. On 0.10.0 with System.Text.Json, prefer `get_Codec` with `codec { }`, `jreq`/`jopt`, `ofJsonText`/`toJsonText`, and check names against the installed package: `Fleece.SystemTextJson.xml` in the NuGet cache lists what exists.

## Escaping

`toJsonText` and `string` use relaxed escaping (`é` and `<` as is); `Encoding.ToString (JsonWriterOptions (...))` uses the options' encoder, the default escaping non-ASCII and HTML characters. Choose the one the output's readers expect, and keep it when replacing hand-written JSON so the output doesn't change.

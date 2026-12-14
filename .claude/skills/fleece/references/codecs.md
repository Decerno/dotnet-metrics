# Codecs

Every block assumes:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
#r "nuget: Fleece.SystemTextJson, 0.10.0"
open Fleece
open Fleece.SystemTextJson
```

A codec is one definition used both ways. For a record, `codec { }` names each field with `jreq` (required) or `jopt` (optional, any type with a zero such as `option`, `voption` or `list`), each with a getter from the record; `ofObjCodec` turns the object codec into a value codec. Name the member `get_Codec`, so `toJsonText`, `ofJsonText` and nested fields find it.

```fsharp
type Person =
    { Name: string
      Age: int option
      Tags: string list }
    static member get_Codec () =
        codec {
            let! name = jreq "name" (fun x -> Some x.Name)
            and! age = jopt "age" (fun x -> x.Age)
            and! tags = jreq "tags" (fun x -> Some x.Tags)
            return { Name = name; Age = age; Tags = tags }
        }
        |> ofObjCodec

let text = toJsonText { Name = "Ann"; Age = None; Tags = [ "a" ] }
let back: ParseResult<Person> = ofJsonText text
printfn "%s|%b" text (back = Ok { Name = "Ann"; Age = None; Tags = [ "a" ] })
// expect: {"name":"Ann","tags":["a"]}|true
```

`jopt` leaves the key out when the value is `None`. A codec decodes only the first error (SKILL.md rule 4).

## Unions

List one alternative per case: the case's constructor over a field whose getter matches only that case. Fleece writes the first alternative whose getter returns `Some`, and reads the first that decodes.

```fsharp
type Shape =
    | Circle of radius: float
    | Square of side: float
    static member get_Codec () =
        codec {
            Circle <!> jreq "circle" (function Circle r -> Some r | _ -> None)
            Square <!> jreq "square" (function Square s -> Some s | _ -> None)
        }
        |> ofObjCodec

let shapes: ParseResult<Shape list> = ofJsonText """[{"circle": 3.0}]"""
printfn "%s|%A" (toJsonText [ Circle 1.5; Square 2.0 ]) shapes
// expect: [{"circle":1.5},{"square":2}]|Ok [Circle 3.0]
```

A whole float is written without a fraction (`2`, not `2.0`); reading it back as a `float` works.

## When to use which

- A record or union read and written in the same shape: a codec.
- Only writing, or a shape that differs from the type (computed fields, renamed nesting): `ToJson` with `jobj`.
- Only reading, especially with every error reported: `OfJson` with `.@` and `<.>` (`encoding-and-decoding.md`).
- A type you don't own: the `...With` combinators (`jreqWith`, `joptWith`) take an explicit codec, such as `Codecs.string` or one built with `decoder <-> encoder`; see the upstream README's Combinators section.

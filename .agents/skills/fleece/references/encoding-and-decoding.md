# Encoding and decoding

Every block assumes:

```fsharp
#r "nuget: FSharpPlus, 1.9.1"
#r "nuget: Fleece.SystemTextJson, 0.10.0"
open System.Text.Json
open Fleece
open Fleece.SystemTextJson
```

## Writing JSON

`jobj` builds an object from pairs; `"key" .= value` encodes any value Fleece knows (numbers, strings, options, lists, arrays, maps, records with codecs, `Encoding` itself); `"key" .=? option` leaves the key out when the option is `None`, where `.=` writes `null`. A static `ToJson` member makes a type encodable.

```fsharp
type Point =
    { X: int
      Label: string option }
    static member ToJson (p: Point) = jobj [ "x" .= p.X; "label" .=? p.Label ]

printfn "%s|%s" (toJsonText { X = 1; Label = None }) (toJsonText { X = 1; Label = Some "a" })
// expect: {"x":1}|{"x":1,"label":"a"}
```

Annotate a value built from `jobj` or `JNull` as `Encoding`: nothing else fixes its type (`pitfalls.md`, FS0071). A pair can also be written as a tuple, which is how to put a ready-made `Encoding` in:

```fsharp
let nested: Encoding = jobj [ "a" .= [ 1; 2 ]; "b" .= (jobj [ "c" .= "d" ]: Encoding); "e", (JNull: Encoding) ]
printfn "%s" (string nested)
// expect: {"a":[1,2],"b":{"c":"d"},"e":null}
```

`toJsonText` and `string` give compact text with relaxed escaping. For indented output, or the default escaping of `System.Text.Json`, pass writer options:

```fsharp
let e: Encoding = jobj [ "name" .= "é <b>" ]
printfn "%s" ((e.ToString (JsonWriterOptions (Indented = true))).Replace ("\n", " "))
// expect: {   "name": "\u00E9 \u003Cb\u003E" }
```

### Large output

An `Encoding` is a tree held in memory. When a document is too large for that, keep writing its outer structure with a `Utf8JsonWriter` and hand Fleece one element at a time:

```fsharp
type Row =
    { N: int }
    static member ToJson (r: Row) = jobj [ "n" .= r.N ]

let stream = new System.IO.MemoryStream ()
let w = new Utf8JsonWriter (stream)
w.WriteStartArray ()
for r in Seq.init 2 (fun i -> { N = i }) do w.WriteRawValue (toJsonText r)
w.WriteEndArray ()
w.Flush ()
printfn "%s" (System.Text.Encoding.UTF8.GetString (stream.ToArray ()))
// expect: [{"n":0},{"n":1}]
```

## Reading JSON

A static `OfJson` member makes a type decodable. Match the encoding with the active patterns `JObject`, `JArray`, `JString`, `JNumber`, `JBool`, `JNull`; read a required property with `o .@ "key"` and an optional one with `o .@? "key"`, each a `ParseResult`; fail with the `Decode.Fail` helpers.

```fsharp
type Point =
    { X: int
      Label: string option }
    static member OfJson json =
        match json with
        | JObject o ->
            match o .@ "x", o .@? "label" with
            | Ok x, Ok label -> Ok { X = x; Label = label }
            | Error e, _ | _, Error e -> Error e
        | x -> Decode.Fail.objExpected x

let ok: ParseResult<Point> = ofJsonText """{"x": 2}"""
let bad: ParseResult<Point> = ofJsonText """{"x": "no"}"""
printfn "%A|%s" (ok |> Result.map _.X) (match bad with Error e -> string e | Ok _ -> "")
// expect: Ok 2|Number expected but got JString while decoding "no" as System.Int32
```

`ofJsonText` parses text; `ofJsonValue` decodes a `JsonElement` from a `JsonDocument` already parsed; `ofJson` decodes an `Encoding`. `string` of a `DecodeError` reads as a message, as above.

```fsharp
type Pair =
    { A: int }
    static member OfJson json =
        match json with
        | JObject o -> o .@ "a" |> Result.map (fun a -> { A = a })
        | x -> Decode.Fail.objExpected x

let doc = JsonDocument.Parse """{"a": 5}"""
let fromElement: ParseResult<Pair> = ofJsonValue doc.RootElement
printfn "%A" (fromElement |> Result.map _.A)
// expect: Ok 5
```

### Every error at once

`DecodeError` has cases `EncodingCaseMismatch`, `NullString`, `IndexOutOfRange`, `InvalidValue`, `PropertyNotFound`, `ParseError`, `Uncategorized` and `Multiple`. `++` merges two into `Multiple`. Decoding with `<*>`, `monad` or `codec { ... and! ... }` stops at the first error; F#+'s zip applicative `<.>` keeps all of them. It needs `open FSharpPlus`, so do this in a decoder kept apart from codec definitions (SKILL.md rule 2).

```fsharp
open FSharpPlus

let both (text: string) : ParseResult<string * int> =
    match (ofJsonText text: ParseResult<Encoding>) with
    | Ok (JObject o) -> tuple2 <!> (o .@ "name") <.> (o .@ "age")
    | Ok x -> Decode.Fail.objExpected x
    | Error e -> Error e

match both """{"name": 3, "age": "x"}""" with
| Error (Multiple errors) -> printfn "%d" errors.Length
| _ -> printfn "one"
// expect: 2
```

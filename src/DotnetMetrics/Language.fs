/// The languages this analyzes. The pipeline only ever sees an adapter;
/// adding a language means writing one and listing it here.
module DotnetMetrics.Language

type Adapter =
    { Id: string
      Extensions: Set<string>
      Patterns: PatternSyntax
      /// Given the attributes that mark tests, a file's path and its source.
      Parse: Set<string> -> string -> string -> ParsedFile }

let private languages =
    [ { Id = "csharp"; Extensions = set [ "cs" ]; Patterns = Braces; Parse = CSharp.parse }
      { Id = "vb"; Extensions = set [ "vb" ]; Patterns = PatternSyntax.VisualBasic; Parse = VisualBasic.parse }
      { Id = "fsharp"; Extensions = set [ "fs"; "fsx" ]; Patterns = PatternSyntax.FSharp; Parse = FSharpLang.parse } ]

let private extension (path: string) =
    let name = path.Split('/') |> Array.last
    match name.LastIndexOf '.' with
    | -1 -> None
    | dot -> Some (name.Substring(dot + 1).ToLowerInvariant ())

let ofPath path =
    extension path |> Option.bind (fun ext -> languages |> List.tryFind (fun l -> l.Extensions.Contains ext))

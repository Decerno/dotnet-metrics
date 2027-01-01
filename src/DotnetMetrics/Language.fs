/// The languages this analyzes. The pipeline only ever sees an adapter;
/// adding a language means writing one and listing it here.
module DotnetMetrics.Language

type Adapter =
    { Id: SourceLanguage
      Extensions: Set<string>
      Patterns: PatternSyntax
      /// The keywords a member access names its own object by, as body tokens spell them.
      SelfQualifiers: Set<string>
      /// Given the attributes that mark tests, what a type check settled, a file's path and its source.
      Parse: Set<string> -> Resolved -> string -> string -> ParsedFile }

let private languages =
    [ { Id = SourceLanguage.CSharp; Extensions = set [ "cs" ]; Patterns = Braces; SelfQualifiers = set [ "this" ]; Parse = CSharp.parse }
      { Id = SourceLanguage.VisualBasic; Extensions = set [ "vb" ]; Patterns = PatternSyntax.VisualBasic; SelfQualifiers = set [ "me"; "myclass" ]; Parse = VisualBasic.parse }
      // a self identifier is a local, named as each member likes
      { Id = SourceLanguage.FSharp; Extensions = set [ "fs"; "fsx" ]; Patterns = PatternSyntax.FSharp; SelfQualifiers = Set.empty; Parse = FSharpLang.parse } ]

let private byId = languages |> List.map (fun adapter -> adapter.Id, adapter) |> Map.ofList

let forLanguage language = byId[language]

let private extension (path: string) =
    let name = path.Split('/') |> Array.last
    match name.LastIndexOf '.' with
    | -1 -> None
    | dot -> Some (name.Substring(dot + 1).ToLowerInvariant ())

let ofPath path =
    extension path |> Option.bind (fun ext -> languages |> List.tryFind (fun l -> l.Extensions.Contains ext))

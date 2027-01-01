/// Cleanup candidates: methods and functions nothing seems to use.
///
/// Counting goes by name and is deliberately conservative: any identifier of
/// that name outside the definition counts as a use, and overrides, interface
/// members, attributed members and entry points are never candidates. It can't
/// see reflection or callers outside the analyzed files, so a public method
/// listed here may still be API; a project names its API namespaces to keep
/// them off the list.
module DotnetMetrics.Cleanup

open FSharpPlus

let private candidateKinds = set [ DefinitionKind.Method; DefinitionKind.Function ]

/// How often f names itself: once where it is declared, plus each time its
/// own body calls it, as code in its language compares names.
let private selfRefs language (f: FunctionMetrics) =
    1 + (f.References |> List.filter (fun r -> Syntax.sameName language (Syntax.referenceName r) f.SimpleName) |> List.length)

let private mentionsOf (counts: Map<string, int>) name = Map.tryFind name counts |> Option.defaultValue 0

/// Counts re-keyed the way code in language looks names up.
let private keyed language (counts: Map<string, int>) =
    counts |> Map.fold (fun acc k v -> let key = Syntax.nameKey language k in Map.add key (v + mentionsOf acc key) acc) Map.empty

let private sum (maps: Map<string, int> seq) = maps |> Seq.fold (Map.unionWith (+)) Map.empty

let private candidates (file: FileMetrics) isPrivate =
    if file.Context.Test then []
    else file.Functions |> List.filter (fun f -> candidateKinds.Contains f.Kind && f.Private = isPrivate && not f.Pinned)

let private entry (file: FileMetrics) (f: FunctionMetrics) = { Path = file.Path; Name = f.Name; Line = f.Line }

/// Mentions in f's file and in the other files of its language that declare a
/// type enclosing it, where more parts of a partial type may live.
let private privateMentions (files: FileMetrics list) (file: FileMetrics) (f: FunctionMetrics) =
    let key = Syntax.nameKey file.Language
    let enclosing = f.Container.Split '.' |> Array.map key |> Set.ofArray
    let parts =
        files
        |> List.filter (fun o ->
            o.Path <> file.Path && o.Language = file.Language && o.Declares |> List.exists (key >> enclosing.Contains))
    sum (file :: parts |> List.map (fun o -> keyed o.Language o.Mentions))

let unusedPrivate (files: FileMetrics list) =
    [ for file in files do
          for f in candidates file true do
              let mentions = privateMentions files file f
              if mentionsOf mentions (Syntax.nameKey file.Language f.SimpleName) - selfRefs file.Language f <= 0 then yield entry file f ]

let private namespacePattern (pattern: string) =
    System.Text.RegularExpressions.Regex ("^" + System.Text.RegularExpressions.Regex.Escape(pattern).Replace ("\\*", ".*") + "$")

/// Public methods and functions nothing in the project mentions, outside
/// mentions included, API namespaces and paths left out.
let unusedPublic (files: FileMetrics list) (outside: Map<string, int>) root (apiNamespaces: string list) (apiPaths: string list) =
    // a VB file's mention of PROCESS calls Process; a C# or F# one doesn't
    let caseless, exact = files |> List.partition (fun f -> Syntax.caseInsensitive f.Language)
    let exactTotal = sum (outside :: (exact |> List.map _.Mentions))
    let caselessTotal = sum (caseless |> List.map (fun f -> keyed f.Language f.Mentions))
    let total name = mentionsOf exactTotal name + mentionsOf caselessTotal (Syntax.nameKey SourceLanguage.VisualBasic name)
    let patterns = apiNamespaces |> List.map namespacePattern
    let api (file: FileMetrics) =
        file.Namespaces |> List.exists (fun ns -> patterns |> List.exists (fun p -> p.IsMatch ns))
        || Paths.excluded apiPaths (Paths.relative root file.Path)
    [ for file in files do
          if not (api file) then
              for f in candidates file false do
                  if total f.SimpleName - selfRefs file.Language f <= 0 then yield entry file f ]

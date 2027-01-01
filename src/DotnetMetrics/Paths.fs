/// Paths relative to the analysis root, and the glob patterns that select them.
module DotnetMetrics.Paths

open System.Text.RegularExpressions

let private cleanDir (dir: string) =
    let d = Regex.Replace (Regex.Replace (defaultArg (Option.ofObj dir) "", "^\\./", ""), "/+$", "")
    if d = "." then "" else d

let relative root (path: string) =
    let prefix = cleanDir root + "/"
    if path.StartsWith prefix then path.Substring prefix.Length else path

let prefixed root path =
    match cleanDir root with
    | "" -> path
    | d -> d + "/" + path

let private globTokens = Regex ("\\*\\*/|\\*\\*|\\*|\\?|\\[!?[^\\]/!][^\\]/]*\\]|[^*?\\[]+|\\[")

let private tokenRegex (token: string) =
    match token with
    | "**/" -> "(?:.*/)?"
    | "**" -> ".*"
    | "*" -> "[^/]*"
    | "?" -> "[^/]"
    | _ when token.Length > 2 && token.StartsWith "[" -> "[" + Regex.Replace (token.Substring 1, "^!", "^")
    | literal -> Regex.Escape literal

/// A pattern as a regex that also matches what lies under what it names, so a
/// bare directory covers its contents. `[A-Z]` and `[!0-9]` match one character.
/// A leading ./ and backslash separators are allowed.
let private globRegex =
    let cache = System.Collections.Concurrent.ConcurrentDictionary<string, Regex> ()
    fun (glob: string) ->
        cache.GetOrAdd (glob, fun glob ->
            let pattern = (Regex.Replace (glob.Replace ('\\', '/'), "^(?:\\./)+", "")).TrimEnd '/'
            let body = globTokens.Matches pattern |> Seq.map (fun m -> tokenRegex m.Value) |> String.concat ""
            Regex ("^" + body + "(?:/.*)?$"))

let globMatch glob (path: string) = (globRegex glob: Regex).IsMatch path

let excluded globs path = globs |> Seq.exists (fun g -> globMatch g path)

/// Is path one of the entries, or under one naming a directory with a trailing slash?
let ignored (entries: string seq) (path: string) =
    entries |> Seq.exists (fun e -> if e.EndsWith "/" then path.StartsWith e else e = path)

let private plainName (pattern: string) = pattern.IndexOfAny [| '*'; '?'; '/' |] < 0

let private directories (path: string) =
    let parts = path.Split '/'
    parts[.. parts.Length - 2] |> Set.ofArray

/// Is a relative path under a test directory? A plain pattern names a directory
/// at any depth; any other is a glob.
let testFile patterns path =
    let dirs = directories path
    patterns |> Seq.exists (fun p -> if plainName p then Set.contains p dirs else globMatch p path)

/// Is a relative path inside one of the relative directories, "" being the root?
let under (dirs: string seq) (path: string) =
    dirs |> Seq.exists (fun d -> d = "" || path.StartsWith (d + "/"))

/// Directory names pruned by both the source walk and history selection.
let skippedDirectory (name: string) =
    name.StartsWith "." || name = "bin" || name = "obj" || name = "packages" || name = "node_modules"

let underSkippedDirectory path = directories path |> Set.exists skippedDirectory

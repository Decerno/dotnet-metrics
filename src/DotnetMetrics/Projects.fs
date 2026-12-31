/// Project files as MSBuild evaluates them for an IDE: a design-time build
/// through `dotnet msbuild`, which gives the compiler's command line without
/// compiling. Restoring and the design-time build write to the project's obj/,
/// as an IDE's do.
module DotnetMetrics.Projects

open System
open System.Diagnostics
open System.IO
open System.Text.Json

/// A compiler reference, and the project file it is built from when it comes
/// from a ProjectReference.
type Reference = { Path: string; Project: string option }

type Evaluated =
    { File: string
      /// The compiler's options, source files among them, relative paths as given.
      Arguments: string list
      References: Reference list }

let private timeout = TimeSpan.FromMinutes 10.0

/// The first error MSBuild printed, else its last line.
let private reason (output: string) =
    let lines = output.Split ('\n', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
    lines
    |> Array.tryFind (fun l -> l.Contains ": error ")
    |> Option.orElse (Array.tryLast lines)
    |> Option.defaultValue "no output"

let private msbuild (project: string) (args: string list) : Result<JsonDocument, string> =
    let info = ProcessStartInfo ("dotnet", WorkingDirectory = Path.GetDirectoryName project, RedirectStandardOutput = true, RedirectStandardError = true)
    for a in [ "msbuild"; project; "-nologo"; "-nodeReuse:false" ] @ args do
        info.ArgumentList.Add a
    // a host that runs under MSBuild, such as `dotnet run`, must not pick the SDK for it
    for v in [ "MSBuildExtensionsPath"; "MSBuildSDKsPath"; "MSBUILD_EXE_PATH" ] do
        info.Environment.Remove v |> ignore
    info.Environment["DOTNET_CLI_UI_LANGUAGE"] <- "en"
    info.Environment["DOTNET_NOLOGO"] <- "1"
    try
        use p = Process.Start info
        let err = p.StandardError.ReadToEndAsync ()
        let out = p.StandardOutput.ReadToEndAsync ()
        if not (p.WaitForExit timeout) then
            p.Kill true
            Error "timed out"
        elif p.ExitCode <> 0 then Error (reason (out.Result + "\n" + err.Result))
        else
            try Ok (JsonDocument.Parse out.Result) with e -> Error ("unreadable output: " + e.Message)
    with e -> Error e.Message

let private property (doc: JsonDocument) (name: string) =
    match doc.RootElement.TryGetProperty "Properties" with
    | true, ps ->
        match ps.TryGetProperty name with
        | true, v -> v.GetString ()
        | _ -> ""
    | _ -> ""

let private items (doc: JsonDocument) (name: string) =
    match doc.RootElement.TryGetProperty "Items" with
    | true, is ->
        match is.TryGetProperty name with
        | true, v -> List.ofSeq (v.EnumerateArray ())
        | _ -> []
    | _ -> []

let private metadata (item: JsonElement) (name: string) =
    match item.TryGetProperty name with
    | true, v when v.ValueKind = JsonValueKind.String && v.GetString () <> "" -> Some (v.GetString ())
    | _ -> None

/// Restore the project and the projects it references, and say which target
/// framework to evaluate it for: its only one, else its first.
let restore (project: string) : Result<string, ProjectFailure> =
    msbuild project [ "-t:Restore"; "-getProperty:TargetFramework"; "-getProperty:TargetFrameworks" ]
    |> Result.map (fun doc ->
        match property doc "TargetFramework" with
        | "" -> (property doc "TargetFrameworks").Split (';', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries) |> Array.tryHead |> Option.defaultValue ""
        | tf -> tf)
    |> Result.mapError (fun why -> { Project = project; Stage = Restore; Reason = why })

let private designTimeTargets =
    "ResolveAssemblyReferencesDesignTime;ResolveProjectReferencesDesignTime;ResolvePackageDependenciesDesignTime;CoreCompile"

/// The compiler's command line for a restored project, read from the item its
/// compile task leaves it in, such as FscCommandLineArgs.
let evaluate (commandLineItem: string) (project: string) (targetFramework: string) : Result<Evaluated, ProjectFailure> =
    let framework = if targetFramework = "" then [] else [ "-p:TargetFramework=" + targetFramework ]
    msbuild
        project
        ([ "-t:" + designTimeTargets
           "-p:DesignTimeBuild=true"
           "-p:SkipCompilerExecution=true"
           "-p:ProvideCommandLineArgs=true"
           "-p:BuildProjectReferences=false"
           // The compiler never runs: SkipCompilerExecution stops it. But MSBuild
           // skips CoreCompile in a project already built, and then lists no
           // command line; an input that never exists makes it list it anyway.
           "-p:NonExistentFile=__NonExistentSubDir__/__NonExistentFile__"
           "-getItem:" + commandLineItem
           "-getItem:ReferencePath" ]
         @ framework)
    |> Result.bind (fun doc ->
        match items doc commandLineItem with
        | [] -> Error $"no {commandLineItem}: not a project its compiler builds"
        | args ->
            Ok
                { File = project
                  Arguments = args |> List.map (fun a -> a.GetProperty("Identity").GetString ())
                  References =
                    items doc "ReferencePath"
                    |> List.map (fun r ->
                        { Path = (metadata r "FullPath").Value
                          Project = metadata r "MSBuildSourceProjectFile" |> Option.filter (fun _ -> metadata r "ReferenceSourceTarget" = Some "ProjectReference") }) })
    |> Result.mapError (fun why -> { Project = project; Stage = DesignTimeBuild; Reason = why })

/// MSBuild can report a reference through a physical directory while discovery
/// went through a symlink, such as /var on macOS. Keep the discovered spelling
/// for both the dependency check and the language checkers' project maps. A
/// project file that is a link itself is a project of its own, as its relative
/// paths start from its own directory.
let private matchReferences (projects: Evaluated list) =
    let physical (file: string) =
        let namesOf (path: string) =
            path.Substring((Path.GetPathRoot path).Length).Split (Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar) |> List.ofArray
        // One name at a time: a link's target can lead through further links,
        // a relative one starts from where the link really is, and a .. after
        // a link leaves the directory it leads to.
        let rec follow links (reached: string) names =
            match names with
            | [] -> reached
            | ("" | ".") :: rest -> follow links reached rest
            | ".." :: rest -> follow links (Path.GetDirectoryName reached |> Option.ofObj |> Option.defaultValue reached) rest
            | name :: rest ->
                let full = Path.Combine (reached, name)
                match FileInfo(full).LinkTarget with
                | null
                | "" -> follow links full rest
                | _ when links = 0 -> raise (IOException "Too many symbolic links")
                | target ->
                    let start = if Path.IsPathRooted target then Path.GetPathRoot (Path.GetFullPath (target, reached)) else reached
                    follow (links - 1) start (namesOf target @ rest)
        try
            let directory = Path.GetDirectoryName (Path.GetFullPath file)
            Path.Combine (follow 40 (Path.GetPathRoot directory) (namesOf directory), Path.GetFileName file)
        with
        | :? IOException | :? UnauthorizedAccessException -> file
    let files = projects |> List.map _.File |> Set.ofList
    let aliases = lazy (files |> Seq.map (fun file -> physical file, file) |> Map.ofSeq)
    let resolve file =
        if files.Contains file then file
        else aliases.Value |> Map.tryFind (physical file) |> Option.defaultValue file
    projects |> List.map (fun p ->
        { p with References = p.References |> List.map (fun r -> { r with Project = Option.map resolve r.Project }) })

/// The projects of evaluated whose ProjectReferences are each among them or
/// built, and a failure for each other, naming a reference that is neither.
/// A project is checked against its references' compilations or their DLLs,
/// and without one it would find type errors in every file.
let rec private prune (evaluated: Evaluated list) : Evaluated list * ProjectFailure list =
    let among = evaluated |> List.map _.File |> Set.ofList
    let unbuilt (p: Evaluated) =
        p.References |> List.tryPick (fun r -> r.Project |> Option.filter (fun q -> not (among.Contains q) && not (File.Exists r.Path)))
    match evaluated |> List.choose (fun p -> unbuilt p |> Option.map (fun q -> p.File, q)) with
    | [] -> evaluated, []
    | missing ->
        let failed = missing |> List.map (fun (p, q) -> { Project = p; Stage = ReferenceResolution; Reason = $"{Path.GetFileName q} is neither built nor checked with it" })
        let rest, more = prune (evaluated |> List.filter (fun p -> not (List.exists (fst >> (=) p.File) missing)))
        rest, failed @ more

let checkable evaluated = evaluated |> matchReferences |> prune

/// What a language's type checks settled in its projects' files, by full path.
type Checked =
    { Facts: Map<string, Resolved>
      Failures: ProjectFailure list
      /// Files whose check found errors or gave up, so left to syntax unless another project checks them.
      TypeErrors: Set<string>
      /// Places settled where syntax guessed otherwise.
      Overturned: Overturned list }

module Checked =
    let empty = { Facts = Map.empty; Failures = []; TypeErrors = Set.empty; Overturned = [] }

    let merge (a: Checked) (b: Checked) =
        { Facts = Map.fold (fun m k v -> if Map.containsKey k m then m else Map.add k v m) a.Facts b.Facts
          Failures = a.Failures @ b.Failures
          TypeErrors = a.TypeErrors + b.TypeErrors
          Overturned = a.Overturned @ b.Overturned }

    /// One file's facts: those settled, against the guesses syntax made at the same places.
    let ofFile (path: string) (fact: Fact) (guesses: ((int * int) * bool) list) (settle: int * int -> bool option) =
        let settled = guesses |> List.choose (fun (at, guess) -> settle at |> Option.map (fun s -> at, s, guess))
        { Facts = Map [ path, Map [ fact, settled |> List.map (fun (at, s, _) -> at, s) |> Map.ofList ] ]
          Failures = []
          TypeErrors = Set.empty
          Overturned =
            [ for (line, column), s, guess in settled do
                  if s <> guess then { Path = path; Line = line; Column = column; Fact = fact; Settled = s } ] }

    /// A file whose check found errors: what it resolved may be right, but none of it is taken.
    let ofTypeErrors (path: string) = { empty with TypeErrors = Set.singleton path }

/// How a language's projects are type-checked: the extension of their project
/// files, the item their compiler's command line is in, and the check.
type Checker =
    { ProjectExtension: string
      CommandLineItem: string
      Check: Evaluated list -> Checked }

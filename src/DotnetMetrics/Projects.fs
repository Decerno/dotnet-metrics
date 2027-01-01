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
/// from a ProjectReference, with the target framework it is built for, "" when
/// MSBuild doesn't say.
type Reference = { Path: string; Project: string option; Framework: string }

type Evaluated =
    { File: string
      Framework: string
      /// It has several target frameworks.
      HasSeveral: bool
      /// Evaluated for a framework other than its first, which another project
      /// references: it is compiled for that one, and its files aren't read.
      OnlyReferenced: bool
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

/// The target framework a reference is to: the nearest MSBuild found, or the
/// one its ProjectReference sets.
let private frameworkOf (reference: JsonElement) =
    let set () =
        metadata reference "SetTargetFramework"
        |> Option.bind (fun s -> s.Split ';' |> Array.tryPick (fun p -> if p.Trim().StartsWith "TargetFramework=" then Some (p.Trim().Substring "TargetFramework=".Length) else None))
    metadata reference "NearestTargetFramework" |> Option.orElseWith set |> Option.defaultValue ""

let private designTimeTargets =
    "ResolveAssemblyReferencesDesignTime;ResolveProjectReferencesDesignTime;ResolvePackageDependenciesDesignTime;ResolveKeySource;CoreCompile"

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
           "-getItem:ReferencePath"
           "-getProperty:TargetFrameworks" ]
         @ framework)
    |> Result.bind (fun doc ->
        match items doc commandLineItem with
        | [] -> Error $"no {commandLineItem}: not a project its compiler builds"
        | args ->
            Ok
                { File = project
                  Framework = targetFramework
                  HasSeveral = property doc "TargetFrameworks" <> ""
                  OnlyReferenced = false
                  Arguments = args |> List.map (fun a -> a.GetProperty("Identity").GetString ())
                  References =
                    items doc "ReferencePath"
                    |> List.map (fun r ->
                        { Path = (metadata r "FullPath").Value
                          Project = metadata r "MSBuildSourceProjectFile" |> Option.filter (fun _ -> metadata r "ReferenceSourceTarget" = Some "ProjectReference")
                          Framework = frameworkOf r }) })
    |> Result.mapError (fun why -> { Project = project; Stage = DesignTimeBuild; Reason = why })

/// MSBuild can report a reference through a physical directory while discovery
/// went through a symlink, such as /var on macOS. Keep the discovered spelling
/// for both the dependency check and the language checkers' project maps. A
/// project file that is a link itself is a project of its own, as its relative
/// paths start from its own directory.
let matchReferences (projects: Evaluated list) =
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

let isFSharp (p: Evaluated) = p.File.EndsWith (".fsproj", StringComparison.OrdinalIgnoreCase)

/// The one among projects that a reference is to, for the framework it needs;
/// none if that isn't known and it could be any of several.
let referenced (projects: Evaluated list) : Reference -> Evaluated option =
    let found = projects |> List.map (fun p -> (p.File, p.Framework), p) |> Map.ofList
    let only = projects |> List.filter (fun p -> not p.HasSeveral) |> List.map (fun p -> p.File, p) |> Map.ofList
    fun r -> r.Project |> Option.bind (fun file -> if r.Framework = "" then only.TryFind file else found.TryFind (file, r.Framework))

/// The projects of evaluated whose ProjectReferences are each among them or
/// built, and a failure for each other, naming a reference that is neither.
/// A project is checked against its references' compilations or their DLLs,
/// and without one it would find type errors in every file. C# and VB projects
/// need the DLL of an F# one, whose check gives them no assembly to read.
let rec private prune (evaluated: Evaluated list) : Evaluated list * ProjectFailure list =
    let find = referenced evaluated
    let missing (p: Evaluated) =
        p.References
        |> List.tryPick (fun r ->
            match r.Project, find r with
            | None, _ -> None
            | _ when File.Exists r.Path -> None
            | Some file, Some q when isFSharp q && not (isFSharp p) -> Some (Path.GetFileName file + " isn't built, and only F# projects can be checked with it")
            | _, Some _ -> None
            | Some file, None -> Some (Path.GetFileName file + " is neither built nor checked with it"))
    match evaluated |> List.choose (fun p -> missing p |> Option.map (fun why -> p, why)) with
    | [] -> evaluated, []
    | failing ->
        let failed = failing |> List.map (fun (p, why) -> { Project = p.File; Stage = ReferenceResolution; Reason = why })
        let rest, more = prune (evaluated |> List.filter (fun p -> not (failing |> List.exists (fun (q, _) -> q.File = p.File && q.Framework = p.Framework))))
        rest, failed @ more

let checkable evaluated = evaluated |> matchReferences |> prune

/// Raised when a project can't be compiled, or read by one referencing it.
exception CannotLoad of LoadStage * reason: string

/// Keep the syntax prediction alongside the compiler's answer for reporting.
type Settled = { Answer: Resolution; Guess: bool }

type FileFacts = { Path: string; Places: Map<int * int, Settled> }

/// What type checks settled in their projects' files, by full path.
type Checked =
    { Files: FileFacts list
      Failures: ProjectFailure list
      /// Files whose check found errors or gave up, so left to syntax unless another project checks them.
      TypeErrors: Set<string> }

module Checked =
    let empty = { Files = []; Failures = []; TypeErrors = Set.empty }

    /// A file whose check found errors: what it resolved may be right, but none of it is taken.
    let ofTypeErrors (path: string) = { empty with TypeErrors = Set.singleton path }

    let ofFile (facts: FileFacts) = { empty with Files = [ facts ] }

    let concat (all: Checked list) =
        { Files = all |> List.collect _.Files
          Failures = all |> List.collect _.Failures
          TypeErrors = all |> List.map _.TypeErrors |> Set.unionMany }

    /// What check, run for each project whose files are read, finds; a project it fails is reported.
    let each (check: Evaluated -> Checked list) (projects: Evaluated list) =
        let failure p stage why = { empty with Failures = [ { Project = p.File; Stage = stage; Reason = why } ] }
        projects
        |> List.filter (fun p -> not p.OnlyReferenced)
        |> List.map (fun p ->
            try Timing.timed ("semantic-check:" + Path.GetFileName p.File) (fun () -> concat (check p))
            with
            | CannotLoad (stage, why) -> failure p stage why
            | e -> failure p TypeCheck e.Message)
        |> concat

    /// Each file's facts. Of a file several projects compile, only what they
    /// agree on: a name can mean another thing in each.
    let agreed (found: Checked) : Map<string, FileFacts> =
        let agreeing (all: Settled list) =
            let first = all.Head
            let agrees s = s.Answer.Fact = first.Answer.Fact && s.Answer.Holds = first.Answer.Holds
            if not (List.forall agrees all) then None
            else
                match first.Answer with
                | Resolution.DataRead (owner, _) ->
                    let owners = all |> List.choose _.Answer.DeclaringTypes |> Set.unionMany
                    Some { first with Answer = Resolution.DataRead (owner, owners.Remove owner) }
                | Resolution.NotData
                | Resolution.Named _
                | Resolution.ByRef _ -> Some first
        let together (files: FileFacts list) =
            files
            |> List.collect (_.Places >> Map.toList)
            |> List.groupBy fst
            |> List.choose (fun (at, all) -> all |> List.map snd |> agreeing |> Option.map (fun s -> at, s))
            |> Map.ofList
        found.Files
        |> List.groupBy _.Path
        |> List.map (function
            | path, [ alone ] -> path, alone
            | path, files -> path, { files.Head with Places = together files })
        |> Map.ofList

    let resolved (f: FileFacts) : Resolved =
        f.Places |> Map.map (fun _ s -> s.Answer)

    /// The places settled otherwise than syntax guessed.
    let overturned (f: FileFacts) =
        [ for KeyValue ((line, column), s) in f.Places do
              if s.Answer.Holds <> s.Guess then { Path = f.Path; Line = line; Column = column; Fact = s.Answer.Fact; Settled = s.Answer.Holds } ]

/// The guesses settle has an answer to, with it.
let settledPlaces answer (settle: int * int -> bool option) (guesses: ((int * int) * bool) list) =
    guesses |> List.choose (fun (at, guess) -> settle at |> Option.map (fun holds -> at, { Answer = answer holds; Guess = guess })) |> Map.ofList

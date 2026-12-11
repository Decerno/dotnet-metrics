/// Test projects told apart by what their project file references, read as
/// plain XML without evaluating MSBuild.
module DotnetMetrics.TestProjects

open System
open System.Xml.Linq

let isProjectFile (path: string) =
    [ ".csproj"; ".fsproj"; ".vbproj" ] |> List.exists (fun e -> path.EndsWith (e, StringComparison.OrdinalIgnoreCase))

let private testPackages =
    set [ "microsoft.net.test.sdk"; "xunit"; "xunit.v3"; "nunit"; "mstest"; "mstest.testframework" ]

/// Assemblies an old-style project references directly, without packages.
let private testAssemblies =
    set [ "nunit.framework"; "xunit.core"; "microsoft.visualstudio.qualitytools.unittestframework"; "microsoft.visualstudio.testplatform.testframework" ]

let private sdks (doc: XDocument) =
    [ for e in doc.Descendants () do
          match e.Attribute (XName.Get "Sdk") with
          | null -> ()
          | a -> yield! a.Value.Split ';'
          if e.Name.LocalName = "Sdk" then
              match e.Attribute (XName.Get "Name") with
              | null -> ()
              | a -> yield a.Value ]
    |> List.map (fun s -> s.Split('/').[0].Trim ())

let private includes (doc: XDocument) element =
    [ for e in doc.Descendants () do
          if e.Name.LocalName = element then
              match e.Attribute (XName.Get "Include") with
              | null -> ()
              | a -> yield a.Value.Split(',').[0].Trim().ToLowerInvariant () ]

/// Does the project file set IsTestProject, reference a test framework or the
/// test SDK, or build on the MSTest SDK? An explicit IsTestProject false wins.
let isTestProject (text: string) =
    try
        let doc = XDocument.Parse text
        let isTestProject =
            doc.Descendants () |> Seq.filter (fun e -> e.Name.LocalName = "IsTestProject") |> Seq.tryLast |> Option.map (fun e -> e.Value.Trim().ToLowerInvariant ())
        match isTestProject with
        | Some "true" -> true
        | Some "false" -> false
        | _ ->
            sdks doc |> List.exists (fun s -> s.Equals ("MSTest.Sdk", StringComparison.OrdinalIgnoreCase))
            || includes doc "PackageReference" |> List.exists testPackages.Contains
            || includes doc "Reference" |> List.exists testAssemblies.Contains
    with :? Xml.XmlException -> false

/// The assembly a project file builds: its AssemblyName, else its file name.
let assemblyName (path: string) (text: string) =
    let set =
        try
            XDocument.Parse(text).Descendants ()
            |> Seq.filter (fun e -> e.Name.LocalName = "AssemblyName")
            |> Seq.tryLast
            |> Option.map (fun e -> e.Value.Trim ())
            |> Option.filter (String.IsNullOrEmpty >> not)
        with :? Xml.XmlException -> None
    defaultArg set (IO.Path.GetFileNameWithoutExtension path)

let private assemblies = Collections.Concurrent.ConcurrentDictionary<string, string option> ()

/// The directories above a file, nearest first, no higher than the path as
/// given goes: a relative path's last is the current directory.
let directoriesAbove (path: string) =
    let rec up (dir: string) =
        match dir with
        | null -> []
        | "" -> [ "." ]
        | d -> d :: up (IO.Path.GetDirectoryName d)
    up (IO.Path.GetDirectoryName path)

/// The assembly the nearest .fsproj above an F# file builds.
let assemblyOf (path: string) =
    let built (dir: string) =
        if not (IO.Directory.Exists dir) then None
        else
            IO.Directory.GetFiles (dir, "*.fsproj")
            |> Array.sort
            |> Array.tryHead
            |> Option.map (fun project -> assemblyName project (IO.File.ReadAllText project))
    assemblies.GetOrAdd (path, fun p -> directoriesAbove p |> List.tryPick built)

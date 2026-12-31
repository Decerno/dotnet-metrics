/// --semantic on small projects that restore offline: the F# one needs only
/// the FSharp.Core this repository restores, the VB ones only the SDK's packs.
module DotnetMetrics.Tests.SemanticTests

open System
open System.IO
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private fixtures = Path.Combine (AppContext.BaseDirectory, "Fixtures", "Semantic")

/// The fixtures copied out of the repository, since restoring writes obj/
/// beside each project, and removed when the run ends. Each of edits appends
/// its text to a file.
let private copied (edits: (string * string) list) =
    let files =
        [ for f in Directory.GetFiles (fixtures, "*", SearchOption.AllDirectories) do
              let rel = Path.GetRelativePath(fixtures, f).Replace ('\\', '/')
              if not (rel.Contains "/obj/" || rel.Contains "/bin/") then
                  rel, File.ReadAllText f + (edits |> List.filter (fst >> (=) rel) |> List.map snd |> String.concat "") ]
    let tree = new TempTree (files)
    AppDomain.CurrentDomain.ProcessExit.Add (fun _ -> (tree :> IDisposable).Dispose ())
    tree

/// tree after `dotnet build` of each of projects, as a developer's checkout is.
let private builtIn (tree: TempTree) (projects: string list) =
    for project in projects do
        let info = Diagnostics.ProcessStartInfo ("dotnet", RedirectStandardOutput = true, RedirectStandardError = true)
        for a in [ "build"; Path.Combine (tree.Root, project); "-nologo"; "-nodeReuse:false" ] do
            info.ArgumentList.Add a
        for v in [ "MSBuildExtensionsPath"; "MSBuildSDKsPath"; "MSBUILD_EXE_PATH" ] do
            info.Environment.Remove v |> ignore
        use p = Diagnostics.Process.Start info
        let err = p.StandardError.ReadToEndAsync ()
        let out = p.StandardOutput.ReadToEndAsync ()
        p.WaitForExit ()
        if p.ExitCode <> 0 then failtestf "dotnet build %s failed: %s%s" project out.Result err.Result
    tree

let private analyzed semantic (tree: TempTree) =
    Core.analyzeDir tree.Root { Core.defaultOptions with Root = tree.Root; Semantic = semantic }

let private fixture = lazy (copied [])
let private semantic = lazy (analyzed true fixture.Value)
let private syntaxOnly = lazy (analyzed false fixture.Value)

let private groups (r: AnalysisResult) = r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name)

let private overturned (r: AnalysisResult) =
    r.Semantic.Value.Overturned |> List.map (fun o -> Paths.relative fixture.Value.Root o.Path, o.Line, o.Fact, o.Settled)

let private ifPatterns (r: AnalysisResult) =
    r.Abstractions |> Option.defaultValue [] |> List.map _.Pattern |> List.filter (fun p -> p.StartsWith "If ")

/// The project at file, evaluated, whose one reference is to project, not built.
let private referencing project file : Projects.Evaluated =
    { File = file; Arguments = []; References = [ { Path = Path.ChangeExtension (project, ".dll"); Project = Some project } ] }

[<Tests>]
let tests =
    testList "semantic" [
        if not (OperatingSystem.IsWindows ()) then
            test "a project reference through a directory symlink uses the discovered project path" {
                use tree = new TempTree ([ "lib/src/Lib.vbproj", "" ])
                let link = Path.Combine (tree.Root, "alias")
                Directory.CreateSymbolicLink (link, Path.Combine (tree.Root, "lib")) |> ignore
                let lib: Projects.Evaluated =
                    { File = Path.Combine (link, "src/Lib.vbproj"); Arguments = []; References = [] }
                let app =
                    { lib with File = Path.Combine (tree.Root, "App.vbproj")
                               References = [ { Path = Path.Combine (tree.Root, "Lib.dll")
                                                Project = Some (Path.Combine (tree.Root, "lib/src/Lib.vbproj")) } ] }
                let projects, failures = Projects.checkable [ app; lib ]
                Check.equal failures [] "the library is checked from source"
                Check.equal projects.Head.References.Head.Project (Some lib.File) "the checker can find the compilation"
            }
            test "a project reference is followed through one directory link after another" {
                use tree = new TempTree ([ "real/lib/Lib.vbproj", ""; "real/links/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "real/links/lib", "../lib") |> ignore
                Directory.CreateSymbolicLink (at "links", at "real/links") |> ignore
                Directory.CreateSymbolicLink (at "alias", at "links/lib") |> ignore
                let app = referencing (at "real/lib/Lib.vbproj") (at "App.vbproj")
                let projects, failures = Projects.checkable [ app; { app with File = at "alias/Lib.vbproj"; References = [] } ]
                Check.equal failures [] ""
                Check.equal projects.Head.References.Head.Project (Some (at "alias/Lib.vbproj")) ""
            }
            test "a .. after a link in a link's target leaves the directory that link leads to" {
                use tree = new TempTree ([ "real/Lib.vbproj", ""; "real/folder/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "jump", "real/folder") |> ignore
                Directory.CreateSymbolicLink (at "alias", "jump/..") |> ignore
                Directory.CreateSymbolicLink (at "whole", at "jump/..") |> ignore
                let app = referencing (at "real/Lib.vbproj") (at "App.vbproj")
                for link in [ "alias/Lib.vbproj"; "whole/Lib.vbproj" ] do
                    let projects, failures = Projects.checkable [ app; { app with File = at link; References = [] } ]
                    Check.equal failures [] link
                    Check.equal projects.Head.References.Head.Project (Some (at link)) link
            }
            test "links that lead to each other leave a reference as it is" {
                use tree = new TempTree ([ "real/Lib.vbproj", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "a", "b") |> ignore
                Directory.CreateSymbolicLink (at "b", "a") |> ignore
                let app = referencing (at "a/Lib.vbproj") (at "App.vbproj")
                let _, failures = Projects.checkable [ app; { app with File = at "real/Lib.vbproj"; References = [] } ]
                Check.equal (failures |> List.map _.Project) [ app.File ] ""
            }
            test "a project file that is a link is another project than its target" {
                use tree = new TempTree ([ "b/Lib.vbproj", ""; "a/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                File.CreateSymbolicLink (at "a/Lib.vbproj", at "b/Lib.vbproj") |> ignore
                let app = referencing (at "b/Lib.vbproj") (at "App.vbproj")
                let _, failures = Projects.checkable [ app; { app with File = at "a/Lib.vbproj"; References = [] } ]
                Check.equal (failures |> List.map (fun f -> f.Project, f.Stage)) [ app.File, ReferenceResolution ] "b/Lib.vbproj wasn't loaded"
            }
        test "without --semantic, syntax takes a comparison passed to a function of another file for a named argument" {
            Check.equal (groups syntaxOnly.Value) [ [ "Named.g"; "Named.h" ] ] ""
            Check.isNone syntaxOnly.Value.Semantic ""
        }
        test "every fixture project type-checks, and covers every F# and VB file" {
            let s = semantic.Value.Semantic.Value
            Check.equal (s.Projects, s.Failures, s.FilesChecked, s.FilesGuessed) (3, [], 6, 0) ""
        }
        test "an F# name = value is a named argument only when it names a parameter of the method called" {
            Check.equal (groups semantic.Value |> List.sort) [ [ "Named.c"; "Named.d" ]; [ "Named.g"; "Named.h" ] ] "a and b pass differently named arguments, the rest compare"
            let named = overturned semantic.Value |> List.filter (fun (_, _, fact, _) -> fact = NamedArgument)
            Check.equal named [ for line in 13 .. 14 -> "Named/Named.fs", line, NamedArgument, false ] "check is a function of Helpers.fs"
        }
        test "a VB argument is written to when the overload called takes it ByRef, in metadata too, whatever the method's name" {
            let byRef = overturned semantic.Value |> List.filter (fun (_, _, fact, _) -> fact = ByRefArgument)
            Check.equal byRef [ "ByRef/Calls.vb", 6, ByRefArgument, false; "ByRef/Calls.vb", 12, ByRefArgument, false; "ByRef/Calls.vb", 18, ByRefArgument, false; "ByRef/Calls.vb", 29, ByRefArgument, true; "Counter/Counter.vb", 6, ByRefArgument, true ] "TryLoad takes its last ByVal; Interlocked.Increment takes ByRef; Integer.TryParse was guessed right; Interlocked.Increment((total)) in Copies.vb passes a copy; Calls.Count, of the project Counter references, takes ByRef"
            Check.isEmpty (ifPatterns syntaxOnly.Value) "syntax takes TryLoad's last argument for its result"
            Check.equal (ifPatterns semantic.Value) [ "If TryLoad(Read(?a, Environment.ProcessorCount), ?b) Then Fail(?b + Environment.ExitCode)" ] ""
        }
        test "a project built already is evaluated as one never built" {
            let tree = builtIn (copied []) [ "Counter/Counter.vbproj"; "Named/Named.fsproj" ]
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesGuessed) ([], 6, 0) "the design-time compile ran though the build left it up to date"
        }
        test "a file with type errors is left to syntax and counted, while the rest of its project is checked" {
            let tree = copied [ "Named/Named.fs", "let broken: int = \"no\"\n"; "ByRef/Loader.vb", "Module Broken\n    Sub M()\n        Undefined()\n    End Sub\nEnd Module\n" ]
            let r = analyzed true tree
            let s = r.Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesGuessed, s.FilesWithTypeErrors) ([], 4, 2, 2) "Helpers.fs, Calls.vb, Copies.vb and Counter.vb are checked"
            let places = r.Semantic.Value.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path) |> List.distinct
            Check.equal places [ "ByRef/Calls.vb"; "Counter/Counter.vb" ] "Named.fs keeps its guesses"
            Check.stringContains (Program.semanticNotes s) "4 files checked, 2 left to syntax, 2 of them because of type errors" ""
        }
        test "a warning made an error is no type error" {
            let tree =
                copied
                    [ "Named/Helpers.fs", "let incomplete (x: int option) = match x with Some v -> v\n"
                      "ByRef/Loader.vb", "Module Unused\n    Sub M()\n        Dim never As Integer\n    End Sub\nEnd Module\n" ]
            File.WriteAllText (Path.Combine (tree.Root, "Directory.Build.props"), "<Project><PropertyGroup><TreatWarningsAsErrors>true</TreatWarningsAsErrors></PropertyGroup></Project>")
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 6, 0) ""
        }
        test "a project that doesn't load leaves its files to syntax and is reported" {
            use tree = new TempTree ([ "Broken/Broken.fsproj", "<Project"; "Broken/Broken.fs", "module Broken\nlet f x = ignore(x = 1)\nlet g y = ignore(y = 1)\n" ])
            let r = analyzed true tree
            let s = r.Semantic.Value
            Check.equal (s.Projects, s.FilesChecked, s.FilesGuessed) (1, 0, 1) ""
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage)) [ "Broken/Broken.fsproj", Restore ] ""
            Check.equal (groups r) (groups (analyzed false tree)) "as without --semantic"
        }
        test "a project referencing a C# project leaves its files to syntax and is reported until that project is built" {
            let sdk = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>"
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", sdk + "</Project>"
                      "Lib/Shelf.cs", "public static class Shelf { public static void Take(ref int n) { n++; } }"
                      "App/App.vbproj", sdk + "<ItemGroup><ProjectReference Include=\"../Lib/Lib.csproj\" /></ItemGroup></Project>"
                      "App/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Projects, s.FilesChecked, s.FilesGuessed, s.FilesWithTypeErrors) (1, 0, 1, 0) ""
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage, f.Reason)) [ "App/App.vbproj", ReferenceResolution, "Lib.csproj is neither built nor checked with it" ] ""
            let built = (analyzed true (builtIn tree [ "Lib/Lib.csproj" ])).Semantic.Value
            Check.equal (built.Failures, built.FilesChecked, built.Overturned.Length) ([], 1, 1) "once built, Shelf.Take is found to take n ByRef"
        }
        test "a VB project is checked under its AssemblyName, which InternalsVisibleTo grants Friend members to" {
            let sdk = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFramework>net10.0</TargetFramework>"
            use tree =
                new TempTree (
                    [ "Shelf/Shelf.vbproj", sdk + "</PropertyGroup></Project>"
                      "Shelf/Store.vb", "<Assembly: System.Runtime.CompilerServices.InternalsVisibleTo(\"Consumer\")>\nPublic Module Store\n    Friend Sub Take(ByRef n As Integer)\n        n += 1\n    End Sub\nEnd Module\n"
                      "App/App.vbproj", sdk + "<AssemblyName>Consumer</AssemblyName></PropertyGroup><ItemGroup><ProjectReference Include=\"../Shelf/Shelf.vbproj\" /></ItemGroup></Project>"
                      "App/Use.vb", "Imports Shelf\n\nModule Use\n    Sub Run()\n        Dim n = 0\n        Store.Take(n)\n    End Sub\nEnd Module\n" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 2, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path, o.Settled)) [ "App/Use.vb", true ] "Store.Take takes n ByRef"
        }
        test "a source excluded from a project checked whole adds no place settled or overturned" {
            let tree = copied []
            let s = (Core.analyzeDir tree.Root { Core.defaultOptions with Root = tree.Root; Semantic = true; Exclude = [ "Named/Named.fs" ] }).Semantic.Value
            Check.equal (s.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path) |> List.distinct) [ "ByRef/Calls.vb"; "Counter/Counter.vb" ] ""
            Check.isTrue (s.Settled < semantic.Value.Semantic.Value.Settled) "Named.fs's places aren't counted"
            Check.isFalse ((Program.semanticNotes s).Contains "Named.fs") ""
        }
        test "a project file ignored or excluded is neither restored nor reported" {
            use tree = new TempTree ([ for d in [ "Kept"; "Excluded"; "Ignored" ] -> $"{d}/{d}.fsproj", "<Project" ])
            let r = Core.analyzeDir tree.Root { Core.defaultOptions with Root = tree.Root; Semantic = true; Exclude = [ "Excluded/**" ]; Ignored = [ "Ignored/" ] }
            let s = r.Semantic.Value
            Check.equal (s.Projects, s.Failures |> List.map _.Project) (1, [ "Kept/Kept.fsproj" ]) ""
        }
        test "--semantic, or semantic in the config, says on stderr what it loaded; without, nothing" {
            use tree = new TempTree ([ "Broken/Broken.fsproj", "<Project"; "Broken/Broken.fs", "module Broken\nlet f x = x\n" ])
            let err args = (Program.run ([ tree.Root; "--no-git" ] @ args)).Err
            Check.isNone (err []) ""
            Check.stringStarts (err [ "--semantic" ]).Value "semantic: 0 of 1 projects type-checked" ""
            File.WriteAllText (Path.Combine (tree.Root, Config.fileName), """{ "semantic": true }""")
            Check.stringStarts (err []).Value "semantic: 0 of 1 projects type-checked" "from the config"
        }
    ]

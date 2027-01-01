/// --semantic on small projects that restore offline: the F# ones need only
/// the FSharp.Core this repository restores, the others only the SDK's packs.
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

/// An SDK project of net10.0 with items in it.
let private sdkProject items = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>" + items + "</Project>"

let private referencing project = $"<ItemGroup><ProjectReference Include=\"../{project}\" /></ItemGroup>"

/// A new key pair as an .snk file holds it, and its public key as
/// InternalsVisibleTo names it.
let private signingKey () =
    use rsa = new System.Security.Cryptography.RSACryptoServiceProvider (2048)
    // bytes 4 to 7 say what the key is for: 0x2400 is signing
    let forSigning (blob: byte array) = Array.concat [ blob[..3]; BitConverter.GetBytes 0x2400; blob[8..] ]
    let blob = forSigning (rsa.ExportCspBlob false)
    forSigning (rsa.ExportCspBlob true),
    Array.concat [ BitConverter.GetBytes 0x2400; BitConverter.GetBytes 0x8004; BitConverter.GetBytes blob.Length; blob ]

/// The project at file, evaluated, whose one reference is to project, not built.
let private evaluatedWith project file : Projects.Evaluated =
    { File = file
      Language = SourceLanguage.VisualBasic
      Framework = None
      HasSeveral = false
      Purpose = Projects.ItsFiles
      Arguments = []
      References = [ { Path = Path.ChangeExtension (project, ".dll"); Project = Some { File = project; Framework = None } } ] }

/// The project file its first reference is to.
let private firstReferenced (p: Projects.Evaluated) = p.References.Head.Project |> Option.map _.File

/// What the VB bodies of EffectsTests use and don't declare.
let private vbSupport =
    """Imports System
Public Class Order
    Implements IDisposable
    Public Property Total As Integer
    Default Public Property Item(key As String) As Integer
        Get
            Return 0
        End Get
        Set(value As Integer)
        End Set
    End Property
    Public Property Inner As Order
    Public Function MakeIt() As Order
        Return Me
    End Function
    Public Event Done As Action
    Public Shared Tally As Integer
    Public Slot As Action
    Public Shared Function Count() As Integer
        Tally += 1
        Return Tally
    End Function
    Public Sub Save(xs As Object)
    End Sub
    Public Function NextOne() As Integer
        Total += 1
        Return Total
    End Function
    Public Function Take(i As Integer) As Boolean
        Return True
    End Function
    Public Sub Up(ByRef n As Integer)
        n += 1
    End Sub
    Public Sub Fire()
        RaiseEvent Done()
    End Sub
    Public Sub Dispose() Implements IDisposable.Dispose
    End Sub
End Class
Module Start
    Sub Main()
    End Sub
End Module
Public Module Notes
    Public Marks As Integer
    <System.Runtime.CompilerServices.Extension>
    Public Sub Mark(o As Order)
        Marks += 1
    End Sub
    <System.Runtime.CompilerServices.Extension>
    Public Function Marked(o As Order) As Integer
        Marks += 1
        Return Marks
    End Function
End Module
Public Class Audit
    Public Sub New(x As Object)
    End Sub
End Class
Public Class Base
    Public Property Text As String
    Protected Kept As Integer
    Protected Property Rate(i As Integer) As Integer
        Get
            Return 0
        End Get
        Set(value As Integer)
            Kept = value
        End Set
    End Property
    Protected Shared Pooled As Integer
    Default Public Property Item(key As String) As Integer
        Get
            Return 0
        End Get
        Set(value As Integer)
        End Set
    End Property
    Protected Function Inherited(Optional n As Integer = 0) As Integer
        Return n
    End Function
    Protected Sub Keep(x As Object)
    End Sub
    Protected Sub Rebound()
    End Sub
End Class
"""

/// VB bodies whose last two statements may trade places once types tell what their names are.
let private vbTypedTogether =
    [ "a property of another object is no method", [ "k = o.Total"; "seed = 1" ]
      "a library's shared method doesn't reach the instance", [ "Console.WriteLine(seed)"; "Dim n = Total" ]
      "a library's shared property is no method", [ "x = Console.Out"; "seed = 1" ]
      "an element of a list is no call", [ "k = items(0)"; "Total = 1" ]
      "an element of an array is no call", [ "Dim a = {1, 2}"; "k = a(0)"; "seed = 1" ]
      "a list starts with a parameter", [ "Dim l = New List(Of Integer) From {seed}"; "Dim n = Total" ]
      "a query's variable is no method", [ "Dim q = (From z In items Let w = z Select w).ToList()"; "Dim n = Total" ]
      "a property with arguments is no method", [ "k = Rate(0)"; "seed = 1" ]
      "a loop's own variable is not a local of another loop", [ "For i = 0 To 3 : Next"; "For i = 0 To 5 : Next" ]
      "a property past ?. is no method", [ "x = o?.Total"; "Total = 1" ]
      "a base's property is no method", [ "x = Text"; "seed = 1" ]
      "a base's field after Me is no method", [ "k = Me.Kept"; "seed = 1" ]
      "an enumeration's value is no method", [ "x = DayOfWeek.Friday"; "seed = 1" ]
      "a path of types and namespaces is no method", [ "x = System.Math.PI"; "seed = 1" ] ]

/// VB bodies whose last two statements never trade places, which types alone tell.
let private vbTypedApart =
    [ "a loop over a base's field assigns it", [ "For Kept = 0 To 3 : Next"; "Dim n = Kept" ]
      "a shared field is one place, through any object", [ "o.Tally = 1"; "Dim n = p.Tally" ]
      "a shared field is one place, through an object or its type", [ "o.Tally = 1"; "Dim n = Order.Tally" ]
      "a shared method changes its type, through an object", [ "k = o.Count()"; "Dim n = Order.Tally" ]
      "a shared method changes its type, without parentheses", [ "k = o.Count"; "Dim n = Order.Tally" ]
      "a loop over a base's field assigns it, read through Me", [ "For Kept = 0 To 3 : Next"; "Dim n = Me.Kept" ]
      "a loop over a base's field assigns it for each element, read through Me", [ "For Each Kept In items : Next"; "Dim n = Me.Kept" ]
      "a loop over a module's field assigns it, read through the module", [ "For Marks = 0 To 3 : Next"; "Dim n = Notes.Marks" ]
      "an extension method may change its module", [ "o.Mark()"; "Dim n = Marks" ]
      "an extension method may change its module, past ?.", [ "o?.Mark()"; "Dim n = Notes.Marks" ]
      "an extension method may change its module, in a With", [ "With o : .Mark() : End With"; "Dim n = Marks" ]
      "a setter with arguments may change the instance", [ "Rate(0) = 5"; "Dim n = Kept" ]
      "a setter with arguments may change the instance, through Me", [ "Me.Rate(0) += 5"; "Dim n = Kept" ]
      "a property with arguments may be passed by reference", [ "o.Up(Rate(0))"; "Dim n = Kept" ]
      "a delegate taken by ! may change the instance", [ "Dim acts As New Dictionary(Of String, Action)"; "acts!add()"; "Dim n = Total" ]
      "a query's Let calls a method", [ "Dim q = (From z In items Let w = Fn() Select w).ToList()"; "Dim n = Total" ]
      "a query's Let calls a method without parentheses", [ "Dim q = (From z In items Let w = Fn Where w > 1 Select z).ToList()"; "Dim n = Total" ]
      "a query's Select calls a method for a name", [ "Dim q = (From z In items Select a = z, b = Fn()).ToList()"; "Dim n = Total" ]
      "a query's Let calls a method of its own name", [ "Dim q = (From z In items Let Fn = Fn() Select z).ToList()"; "Dim n = Total" ]
      "a list starts with what an extension method gives", [ "Dim l = New List(Of Integer) From {o.Count(), o.Marked()}"; "Dim n = Marks" ]
      "a list starts with what a shared method gives", [ "Dim l = New List(Of Integer) From {o.Count()}"; "Dim n = Order.Tally" ]
      "a dictionary starts with what a method gives", [ "Dim d = New Dictionary(Of Integer, Integer) From {{1, Fn()}}"; "Dim n = Total" ]
      "a base's shared field is one place", [ "Base.Pooled = 1"; "Dim n = Pooled" ]
      "a delegate that another object's field holds may change the instance", [ "o.Slot()"; "Dim n = Total" ]
      "a function's result may be indexed", [ "k = MakeList(0)"; "Dim n = Total" ]
      "a module's field is one place under a root namespace", [ "Counter = 1"; "Dim n = Globals.Counter" ]
      "a module's field is one place under a root namespace, by its full name", [ "Root.~.Globals.Counter = 1"; "Dim n = Counter" ]
      "a module's field is one place from Global", [ "Global.Root.~.Globals.Counter = 1"; "Dim n = Counter" ] ]

/// The file of each body of EffectsTests, and of each above, in a project that
/// compiles them, and what its type check settled. Each body has a namespace
/// of its own, which a ~ names.
let private vbChecked =
    lazy (
        let bodies =
            [ for label, lines, i, j in EffectsTests.vbApart -> "Plain", label, lines, i, j
              for kind, lines in EffectsTests.vbCrossed -> "Plain", kind, lines, 0, 1
              for label, lines, i, j in EffectsTests.vbTogether -> "Plain", label, lines, i, j
              for label, lines in vbTypedTogether @ vbTypedApart -> "Rooted", label, lines, lines.Length - 2, lines.Length - 1 ]
        let files =
            bodies
            |> List.mapi (fun n (project, label, lines, i, j) ->
                let space = $"Shop{n}"
                let lines = lines |> List.map _.Replace("Shop.", space + ".").Replace("~", space)
                let source = (snd (EffectsTests.vbMethod lines)).Replace ("Namespace Shop\n", $"Namespace {space}\n")
                let source = if project = "Rooted" then source.Replace ("    Private act As", "    Private Function MakeList() As List(Of Integer)\n        Total += 1\n        Return New List(Of Integer) From {1}\n    End Function\n    Private act As") else source
                label, lines, $"{project}/Body{n}.vb", source, i, j)
        let project root = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><OutputType>Exe</OutputType><TargetFramework>net10.0</TargetFramework><RootNamespace>" + root + "</RootNamespace></PropertyGroup></Project>"
        use tree =
            new TempTree (
                [ "Plain/Plain.vbproj", project ""
                  "Plain/Support.vb", vbSupport
                  "Rooted/Rooted.vbproj", project "Root"
                  "Rooted/Support.vb", vbSupport ]
                @ [ for _, _, path, source, _, _ in files -> path, source ]
            )
        let at path = Path.Combine (tree.Root, path)
        let found, _ = Semantic.load [ at "Plain/Plain.vbproj"; at "Rooted/Rooted.vbproj" ]
        let agreed = Projects.Checked.agreed found
        found, tree.Root,
        [ for label, lines, path, source, i, j in files ->
              let resolved = agreed.TryFind (at path) |> Option.map Projects.Checked.resolved |> Option.defaultValue Resolved.none
              label, (lines, EffectsTests.commuteWith resolved (path, source) "M" i j) ])

/// The bodies under these labels whose statements don't commute as expected, by the types.
let private vbUnlike expected labels =
    let _, _, commutes = vbChecked.Value
    let labels = set labels
    [ for label, (lines, found) in commutes do
          if labels.Contains label && found <> (expected, expected) then label, lines, found ]

[<Tests>]
let tests =
    testList "semantic" [
        test "shared owners survive agreement and conflicting reads fall back to syntax" {
            let at = 2, 4
            let check answer =
                Projects.Checked.ofFile { Path = "Shared.cs"; Places = Map [ at, { Answer = answer; Guess = false } ]; Names = None }
            let resolve answers =
                let files = answers |> List.map check |> Projects.Checked.concat |> Projects.Checked.agreed
                Projects.Checked.resolved files["Shared.cs"]
            let read owner = Resolution.DataRead (owner, Set.empty)
            let shared = resolve [ read "A"; read "B"; read "A" ]
            Check.equal shared.Places[at].DeclaringTypes (Some (set [ "A"; "B" ])) ""
            let conflict = resolve [ read "A"; Resolution.NotData ]
            Check.isTrue (Resolved.about OwnData at (fun () -> true) conflict) ""
            Check.isFalse (Resolved.about OwnData at (fun () -> false) conflict) ""
        }
        if not (OperatingSystem.IsWindows ()) then
            test "a project reference through a directory symlink uses the discovered project path" {
                use tree = new TempTree ([ "lib/src/Lib.vbproj", "" ])
                let link = Path.Combine (tree.Root, "alias")
                Directory.CreateSymbolicLink (link, Path.Combine (tree.Root, "lib")) |> ignore
                let lib: Projects.Evaluated =
                    { File = Path.Combine (link, "src/Lib.vbproj"); Language = SourceLanguage.VisualBasic; Framework = None; HasSeveral = false; Purpose = Projects.ItsFiles; Arguments = []; References = [] }
                let app =
                    { lib with File = Path.Combine (tree.Root, "App.vbproj")
                               References = [ { Path = Path.Combine (tree.Root, "Lib.dll")
                                                Project = Some { File = Path.Combine (tree.Root, "lib/src/Lib.vbproj"); Framework = None } } ] }
                let projects, failures = Projects.checkable [ app; lib ]
                Check.equal failures [] "the library is checked from source"
                Check.equal (firstReferenced projects.Head) (Some lib.File) "the checker can find the compilation"
            }
            test "a project reference is followed through one directory link after another" {
                use tree = new TempTree ([ "real/lib/Lib.vbproj", ""; "real/links/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "real/links/lib", "../lib") |> ignore
                Directory.CreateSymbolicLink (at "links", at "real/links") |> ignore
                Directory.CreateSymbolicLink (at "alias", at "links/lib") |> ignore
                let app = evaluatedWith (at "real/lib/Lib.vbproj") (at "App.vbproj")
                let projects, failures = Projects.checkable [ app; { app with File = at "alias/Lib.vbproj"; References = [] } ]
                Check.equal failures [] ""
                Check.equal (firstReferenced projects.Head) (Some (at "alias/Lib.vbproj")) ""
            }
            test "a .. after a link in a link's target leaves the directory that link leads to" {
                use tree = new TempTree ([ "real/Lib.vbproj", ""; "real/folder/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "jump", "real/folder") |> ignore
                Directory.CreateSymbolicLink (at "alias", "jump/..") |> ignore
                Directory.CreateSymbolicLink (at "whole", at "jump/..") |> ignore
                let app = evaluatedWith (at "real/Lib.vbproj") (at "App.vbproj")
                for link in [ "alias/Lib.vbproj"; "whole/Lib.vbproj" ] do
                    let projects, failures = Projects.checkable [ app; { app with File = at link; References = [] } ]
                    Check.equal failures [] link
                    Check.equal (firstReferenced projects.Head) (Some (at link)) link
            }
            test "links that lead to each other leave a reference as it is" {
                use tree = new TempTree ([ "real/Lib.vbproj", "" ])
                let at path = Path.Combine (tree.Root, path)
                Directory.CreateSymbolicLink (at "a", "b") |> ignore
                Directory.CreateSymbolicLink (at "b", "a") |> ignore
                let app = evaluatedWith (at "a/Lib.vbproj") (at "App.vbproj")
                let _, failures = Projects.checkable [ app; { app with File = at "real/Lib.vbproj"; References = [] } ]
                Check.equal (failures |> List.map _.Project) [ app.File ] ""
            }
            test "a project file that is a link is another project than its target" {
                use tree = new TempTree ([ "b/Lib.vbproj", ""; "a/keep", "" ])
                let at path = Path.Combine (tree.Root, path)
                File.CreateSymbolicLink (at "a/Lib.vbproj", at "b/Lib.vbproj") |> ignore
                let app = evaluatedWith (at "b/Lib.vbproj") (at "App.vbproj")
                let _, failures = Projects.checkable [ app; { app with File = at "a/Lib.vbproj"; References = [] } ]
                Check.equal (failures |> List.map (fun f -> f.Project, f.Stage)) [ app.File, ReferenceResolution ] "b/Lib.vbproj wasn't loaded"
            }
        test "every VB body whose effects are tested compiles" {
            let found, root, commutes = vbChecked.Value
            Check.equal found.Failures [] ""
            let wrong = commutes |> List.indexed |> List.filter (fun (n, _) -> found.TypeErrors |> Seq.exists (fun path -> path.EndsWith $"Body{n}.vb")) |> List.map (snd >> snd >> fst)
            Check.equal wrong [] root
        }
        test "VB statements that syntax keeps apart are kept apart by the types too" {
            Check.equal (vbUnlike false ([ for label, _, _, _ in EffectsTests.vbApart -> label ] @ List.map fst EffectsTests.vbCrossed)) [] ""
        }
        test "VB statements that syntax lets trade places may by the types too" {
            Check.equal (vbUnlike true [ for label, _, _, _ in EffectsTests.vbTogether -> label ]) [] ""
        }
        test "VB names that the types show to be no calls let statements trade places" {
            Check.equal (vbUnlike true (List.map fst vbTypedTogether)) [] ""
        }
        test "VB places that only the types show to be one keep statements apart" {
            Check.equal (vbUnlike false (List.map fst vbTypedApart)) [] ""
        }
        test "a VB file that two projects share keeps its names, though their root namespaces differ" {
            let body n (lines: string list) =
                let m = "    Sub M(seed As Integer)\n" + String.concat "" [ for l in lines -> $"        {l}\n" ] + "    End Sub\n"
                $"Module Globals{n}\n    Public Counter{n} As Integer\n{m}End Module\nClass Other{n}\n" + m.Replace ("Sub M(", "Sub M2(") + "End Class\n"
            let loop = body 1 [ "For Counter1 = 0 To 3 : Next"; "Dim n = Globals1.Counter1" ]
            let read = body 2 [ "Dim n = Globals2.Counter2"; "seed = 1" ]
            let conditional = "Class C\n    Private Total As Integer\n#If NEVER Then\n#Else\n    Sub Compiled()\n        Total = 1\n    End Sub\n#End If\n#If NET5_0_OR_GREATER Then\n#Else\n    Sub M(seed As Integer)\n        For Total = 0 To 3 : Next\n        Dim n = Total\n        seed = 1\n    End Sub\n#End If\nEnd Class\n"
            let project = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup><ItemGroup><Compile Include=\"../Shared/*.vb\" /></ItemGroup></Project>"
            use tree =
                new TempTree (
                    [ "One/One.vbproj", project; "Two/Two.vbproj", project
                      "Shared/Loop.vb", loop; "Shared/Read.vb", read; "Shared/If.vb", conditional ]
                )
            let at path = Path.Combine (tree.Root, path)
            let found, _ = Semantic.load [ at "One/One.vbproj"; at "Two/Two.vbproj" ]
            Check.equal (found.Failures, found.TypeErrors) ([], Set.empty) ""
            let agreed = Projects.Checked.agreed found
            let commute path name i j = EffectsTests.commuteWith (Projects.Checked.resolved agreed[at path]) (path, File.ReadAllText (at path)) name i j
            for name in [ "M"; "M2" ] do
                Check.equal (commute "Shared/Loop.vb" name 0 1) (false, false) $"{name}: the loop assigns the field"
                Check.equal (commute "Shared/Read.vb" name 0 1) (true, true) $"{name}: a field read is no call"
            Check.equal (commute "Shared/If.vb" "M" 0 1) (false, false) "code neither project compiles goes by its file"
            Check.equal (commute "Shared/If.vb" "M" 1 2) (true, true) "and its field is no method"
        }
        test "projects agree on a name whose type has another full name in each, if that is one type's alone" {
            let other full = Container (OtherScope full)
            let file names : Projects.Checked = Projects.Checked.ofFile { Path = "A.vb"; Places = Map.empty; Names = Some (Map [ for line, meant in names -> struct (line, 1), meant ]) }
            let names first second =
                let agreed = [ file first; file second ] |> Projects.Checked.concat |> Projects.Checked.agreed
                agreed["A.vb"].Names.Value |> Map.toList |> List.map (fun (struct (line, _), meant) -> line, meant)
            Check.equal (names [ 1, other "P1.A"; 2, other "P1.B"; 3, Variable ] [ 1, other "P2.A"; 2, other "P2.B"; 3, Variable ]) [ 1, other "P1.A"; 2, other "P1.B"; 3, Variable ] "each name for one other"
            Check.equal (names [ 1, other "P1.A"; 2, other "P1.B" ] [ 1, other "P2.A"; 2, other "P2.A" ]) [] "two types are one in the second"
            Check.equal (names [ 1, other "P1.A"; 2, other "P1.A" ] [ 1, other "P2.A"; 2, other "P2.B" ]) [] "one type is two in the second"
            Check.equal (names [ 1, Variable; 2, Callable AnObject ] [ 1, Value ("x", AnObject) ]) [] "another kind, and one the second lacks"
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
        test "VB and F# projects are checked against the C# project they reference as it now reads, built or not" {
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", sdkProject ""
                      "Lib/Shelf.cs", "public static class Shelf { public static void Take(ref int n) { n++; } public static bool Check(bool valid) => valid; }"
                      "Basic/Basic.vbproj", sdkProject (referencing "Lib/Lib.csproj")
                      "Basic/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n"
                      "Sharp/Sharp.fsproj", sdkProject ("<ItemGroup><Compile Include=\"Use.fs\" /></ItemGroup>" + referencing "Lib/Lib.csproj")
                      "Sharp/Use.fs", "module Use\nlet ok = true\nlet run () = Shelf.Check (valid = ok)\n" ]
                )
            let overturned () =
                let s = (analyzed true tree).Semantic.Value
                Check.equal (s.Projects, s.Failures, s.FilesChecked, s.FilesWithTypeErrors) (3, [], 3, 0) ""
                s.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path, o.Fact, o.Settled) |> List.sort
            Check.equal (overturned ()) [ "Basic/Use.vb", ByRefArgument, true ] "never built"
            builtIn tree [ "Lib/Lib.csproj" ] |> ignore
            File.WriteAllText (Path.Combine (tree.Root, "Lib/Shelf.cs"), "public static class Shelf { public static void Take(int n) { } public static bool Fresh(bool valid) => valid; }")
            File.WriteAllText (Path.Combine (tree.Root, "Sharp/Use.fs"), "module Use\nlet run () = Shelf.Fresh (valid = true)\n")
            Check.equal (overturned ()) [] "the DLL still takes n by reference, and has no Fresh"
        }
        test "a C# project referencing an F# one leaves its files to syntax and is reported until that project is built" {
            use tree =
                new TempTree (
                    [ "Lib/Lib.fsproj", sdkProject "<ItemGroup><Compile Include=\"Shelf.fs\" /></ItemGroup>"
                      "Lib/Shelf.fs", "module Shelf\nlet take n = n + 1\n"
                      "App/App.csproj", sdkProject (referencing "Lib/Lib.fsproj")
                      "App/Use.cs", "class Use { int Run() => Shelf.take(1); }" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Projects, s.FilesChecked, s.FilesGuessed, s.FilesWithTypeErrors) (2, 1, 1, 0) ""
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage, f.Reason)) [ "App/App.csproj", ReferenceResolution, "Lib.fsproj isn't built, and only F# projects can be checked with it" ] ""
            let built = (analyzed true (builtIn tree [ "Lib/Lib.fsproj" ])).Semantic.Value
            Check.equal (built.Failures, built.FilesChecked) ([], 2) ""
        }
        test "C# methods over inherited fields, or fields of another part of the type, are copies with other fields" {
            let copy name field = $"int {name}(int[] xs) {{ var n = {field}; foreach (var x in xs) if (x > n) n += x * {field}; return n; }}"
            use tree =
                new TempTree (
                    [ "Shop/Shop.csproj", sdkProject ""
                      "Shop/Base.cs", "class Base { protected int low = 1; protected int High { get; set; } }"
                      "Shop/Derived.cs", "class Derived : Base { " + copy "Lows" "low" + " " + copy "Highs" "this.High" + " }"
                      "Shop/Part1.cs", "partial class Parts { int low = 1; int high = 2; }"
                      "Shop/Part2.cs", "partial class Parts { " + copy "Lows" "low" + " " + copy "Highs" "high" + " }" ]
                )
            let copies (r: AnalysisResult) = r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name |> List.sort)
            let names = [ for t in [ "Derived"; "Parts" ] do for m in [ "Highs"; "Lows" ] -> t + "." + m ]
            Check.equal (copies (analyzed false tree) |> List.filter (fun (m, _) -> m = FieldsRenamed)) [] "syntax sees no field"
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 4) ""
            Check.equal (copies r |> List.filter (fun (m, _) -> m = FieldsRenamed) |> List.collect snd |> List.sort) names ""
        }
        test "a C# name is its type's data only when the compiler finds it there" {
            let body = "using System.Text;\nclass Outer {\n    static int shared = 1;\n    Encoding Encoding { get; } = null;\n    int Own() => Encoding.UTF8.GetByteCount(Encoding.ToString());\n    class Inner(int seed) {\n        event System.Action Changed;\n        int Run() { Changed?.Invoke(); return shared + seed; }\n    }\n}\n"
            use tree = new TempTree ([ "Shop/Shop.csproj", sdkProject ""; "Shop/Outer.cs", body ])
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked) ([], 1) ""
            Check.equal (s.Overturned |> List.map (fun o -> o.Line, o.Column, o.Settled)) [ 5, 18, false ] "the first Encoding is the type"
        }
        test "a C# project is checked against the VB project it references, whose constants it is compiled with" {
            use tree =
                new TempTree (
                    [ "Lib/Lib.vbproj", sdkProject ""
                      "Lib/Shelf.vb", "Public Class Shelf\n#If NET Then\n    Protected Size As Integer = 1\n#End If\nEnd Class\n"
                      "App/App.csproj", sdkProject (referencing "Lib/Lib.vbproj")
                      "App/Use.cs", "class Use : Lib.Shelf { int Run() => Size; }" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 2, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> o.Fact, o.Settled)) [ OwnData, true ] "Size is Shelf's"
        }
        test "a project with several target frameworks is referenced for the one each project needs" {
            let several = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFrameworks>net9.0;net10.0</TargetFrameworks><DisableImplicitFrameworkReferences>false</DisableImplicitFrameworkReferences></PropertyGroup></Project>"
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", several
                      "Lib/Shelf.cs", "public class Shelf {\n#if NET10_0\n    protected int size = 1;\n    public static void Take(int n) { }\n#else\n    public static void Take(ref int n) { }\n#endif\n}"
                      "App/App.csproj", sdkProject (referencing "Lib/Lib.csproj")
                      "App/Use.cs", "class Use : Shelf { int Run() => size; }"
                      "Basic/Basic.vbproj", sdkProject (referencing "Lib/Lib.csproj")
                      "Basic/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Projects, s.Failures, s.FilesChecked, s.FilesWithTypeErrors) (3, [], 3, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path, o.Settled)) [ "App/Use.cs", true ] "Take takes n by value on net10.0"
            let project = Path.Combine (tree.Root, "Basic/Basic.vbproj")
            File.WriteAllText (project, File.ReadAllText(project).Replace ("Lib.csproj\"", "Lib.csproj\" SetTargetFramework=\"TargetFramework=net10.0\" SkipGetTargetFrameworkProperties=\"true\""))
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.Overturned.Length) ([], 1) "the reference sets the framework itself"
        }
        test "a reference that sets an empty target framework is to the project as it is evaluated for its own" {
            let reference = "<ItemGroup><ProjectReference Include=\"../Lib/Lib.csproj\" SetTargetFramework=\"TargetFramework=\" SkipGetTargetFrameworkProperties=\"true\" /></ItemGroup>"
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", sdkProject ""
                      "Lib/Shelf.cs", "public static class Shelf { public static void Take(ref int n) { n++; } }"
                      "Basic/Basic.vbproj", sdkProject reference
                      "Basic/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Projects, s.Failures, s.FilesChecked, s.FilesWithTypeErrors) (2, [], 2, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> Paths.relative tree.Root o.Path, o.Settled)) [ "Basic/Use.vb", true ] "Take takes n by reference"
        }
        test "a project that names no target framework is checked" {
            // no SDK project: its own targets give the compiler's command line
            let empty = [ "Restore"; "ResolveAssemblyReferencesDesignTime"; "ResolveProjectReferencesDesignTime"; "ResolvePackageDependenciesDesignTime"; "ResolveKeySource" ]
            let arguments = $"/reference:{typeof<obj>.Assembly.Location};Code.cs"
            let project =
                "<Project>"
                + (empty |> List.map (fun t -> $"<Target Name=\"{t}\" />") |> String.concat "")
                + $"<Target Name=\"CoreCompile\"><ItemGroup><CscCommandLineArgs Include=\"{arguments}\" /></ItemGroup></Target></Project>"
            use tree = new TempTree ([ "Bare/Bare.csproj", project; "Bare/Code.cs", "class Code { int low = 1; int Run() => low; }" ])
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Projects, s.Failures, s.FilesChecked, s.FilesWithTypeErrors) (1, [], 1, 0) ""
        }
        test "a project is reported, not checked against an old DLL, when one it references has errors in its declarations" {
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", sdkProject ""
                      "Lib/Shelf.cs", "public static class Shelf { public static void Take(ref int n) { n++; } }"
                      "App/App.vbproj", sdkProject (referencing "Lib/Lib.csproj")
                      "App/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n" ]
                )
            builtIn tree [ "Lib/Lib.csproj" ] |> ignore
            File.WriteAllText (Path.Combine (tree.Root, "Lib/Shelf.cs"), "public static class Shelf { public static void Take(int n) { } public static Missing Next; }")
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage, f.Reason)) [ "App/App.vbproj", ReferenceResolution, "Lib.csproj has errors in its declarations" ] ""
            Check.equal (s.FilesChecked, s.Overturned) (0, []) ""
        }
        test "a C# file two projects compile keeps only what is true in both" {
            let shared = "using static Limits;\nclass X : Base { int F() => low; int G() => high; }"
            use tree =
                new TempTree (
                    [ "Shared/X.cs", shared
                      "A/A.csproj", sdkProject "<ItemGroup><Compile Include=\"../Shared/X.cs\" /></ItemGroup>"
                      "A/Base.cs", "class Base { protected int low = 1, high = 2; } static class Limits { }"
                      "B/B.csproj", sdkProject "<ItemGroup><Compile Include=\"../Shared/X.cs\" /></ItemGroup>"
                      "B/Base.cs", "class Base { protected int low = 1; } static class Limits { public const int high = 2; }" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 3, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> o.Line, o.Column, o.Settled)) [ 2, 29, true ] "low; high is a constant of Limits in B"
        }
        test "C# bodies that swap the fields of a type two projects compile, or properties one of them overrides, are no copies" {
            let body name a b = $"int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b}; return n; }}"
            let shared = sdkProject "<ItemGroup><Compile Include=\"../Shared/*.cs\" /></ItemGroup>"
            use tree =
                new TempTree (
                    [ "Shared/Range.cs", "class Range { protected int start = 1, end = 2; }"
                      "Shared/Forward.cs", "class Forward : Range { " + body "Up" "start" "end" + " }"
                      "A/A.csproj", shared
                      "B/B.csproj", shared
                      "B/Backward.cs", "class Backward : Range { " + body "Down" "end" "start" + " }"
                      "B/Span.cs", "class Span { protected virtual int Low => 1; protected virtual int High => 2; " + body "Width" "Low" "High" + " }"
                      "B/Wide.cs", "class Wide : Span { protected override int Low => 3; protected override int High => 4; " + body "Depth" "High" "Low" + " }" ]
                )
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 5) ""
            let groups = r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name)
            for swapped in [ [ "Backward.Down"; "Forward.Up" ]; [ "Span.Width"; "Wide.Depth" ] ] do
                Check.isFalse (groups |> List.exists (fun g -> swapped |> List.forall (fun name -> List.contains name g))) (String.concat " and " swapped)
        }
        test "C# bodies that swap a type's inherited fields, or those of its other part, are no copies" {
            let body name a b = $"int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b}; return n; }}"
            use tree =
                new TempTree (
                    [ "Shop/Shop.csproj", sdkProject ""
                      "Shop/Base.cs", "class Range { protected int start = 1, end = 2; }"
                      "Shop/Derived.cs", "class Forward : Range { " + body "Up" "start" "end" + " } class Backward : Range { " + body "Down" "end" "start" + " }"
                      "Shop/PartA.cs", "partial class Span { int low = 1; " + body "Width" "high" "low" + " }"
                      "Shop/PartB.cs", "partial class Span { int high = 2; " + body "Depth" "low" "high" + " }" ]
                )
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 4) ""
            let groups = r.RepeatedBodies |> List.map (fun g -> g.Definitions |> List.map _.Name |> List.sort)
            for swapped in [ [ "Backward.Down"; "Forward.Up" ]; [ "Span.Depth"; "Span.Width" ] ] do
                Check.isFalse (groups |> List.exists (fun g -> swapped |> List.forall (fun name -> List.contains name g))) (String.concat " and " swapped)
        }
        test "a C# file that relies on generated code type-checks" {
            let razor = "<Project Sdk=\"Microsoft.NET.Sdk.Razor\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup><ItemGroup><FrameworkReference Include=\"Microsoft.AspNetCore.App\" /></ItemGroup></Project>"
            use tree =
                new TempTree (
                    [ "Shop/Shop.csproj", razor
                      "Shop/Code.cs", "using System.Text.RegularExpressions;\npartial class Code { [GeneratedRegex(\"a+\")] private static partial Regex Pattern(); }"
                      "Shop/Counter.razor", "@inherits Microsoft.AspNetCore.Components.ComponentBase\n<p>@count</p>\n"
                      "Shop/Counter.razor.cs", "namespace Shop;\npublic partial class Counter { int count; void Add() { count++; StateHasChanged(); } }" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 2, 0) "Pattern's body and Counter's base class are generated"
        }
        test "a source generator that isn't built or doesn't load is reported for each project using it" {
            let app = sdkProject "<ItemGroup><Analyzer Include=\"../Missing.dll\" /><Analyzer Include=\"../Broken.dll\" /></ItemGroup>"
            use tree = new TempTree ([ "Broken.dll", "no assembly"; "A/A.csproj", app; "A/A.cs", "class A { }"; "B/B.csproj", app; "B/B.cs", "class B { }" ])
            let s = (analyzed true tree).Semantic.Value
            Check.equal s.FilesChecked 2 "no file needs their code"
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage, f.Reason.Split(' ').[0])) [ for p in [ "A/A.csproj"; "B/B.csproj" ] do for dll in [ "Missing.dll"; "Broken.dll:" ] -> p, SourceGeneration, dll ] ""
            Check.stringStarts (Program.semanticNotes s) "semantic: 2 of 2 projects type-checked" ""
        }
        test "a signed C# project sees the internals granted to its public key" {
            let pair, publicKey = signingKey ()
            let signed = "<PropertyGroup><SignAssembly>true</SignAssembly><AssemblyOriginatorKeyFile>../key.snk</AssemblyOriginatorKeyFile></PropertyGroup>"
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", sdkProject (signed + "<ItemGroup><InternalsVisibleTo Include=\"App\" Key=\"" + Convert.ToHexString publicKey + "\" /></ItemGroup>")
                      "Lib/Shelf.cs", "class Shelf { internal int Size = 1; }"
                      "App/App.csproj", sdkProject (signed + referencing "Lib/Lib.csproj")
                      "App/Use.cs", "class Use : Shelf { int Run() => Size; }" ]
                )
            File.WriteAllBytes (Path.Combine (tree.Root, "key.snk"), pair)
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 2, 0) ""
            Check.equal (s.Overturned |> List.map (fun o -> o.Fact, o.Settled)) [ OwnData, true ] ""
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
        test "a shared file's swapped fields, declared by another type in each project, are no copies" {
            let body name a b = $"int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b}; return n; }}"
            let shared = sdkProject "<ItemGroup><Compile Include=\"../Shared/*.cs\" /></ItemGroup>"
            let range = "class Range { protected int start = 1, end = 2; }"
            for swapping in [ "A"; "B" ] do
                use tree =
                    new TempTree (
                        [ "Shared/Forward.cs", "class Forward : Range { " + body "Up" "start" "end" + " }"
                          "A/A.csproj", shared
                          "A/Range.cs", range
                          "B/B.csproj", shared
                          "B/Range.cs", range
                          $"{swapping}/Backward.cs", "class Backward : Range { " + body "Down" "end" "start" + " }" ]
                    )
                let r = analyzed true tree
                Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 4) ""
                Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name)) [] swapping
        }
        test "a file two projects compile keeps each one's declaring type of a field it names again under a condition" {
            let body name a b more = $"int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b};\n{more}\nreturn n; }}"
            let project constants = sdkProject (constants + "<ItemGroup><Compile Include=\"../Shared/*.cs\" /></ItemGroup>")
            let range = "class Range { protected int start = 1, end = 2; }"
            use tree =
                new TempTree (
                    [ "Shared/Forward.cs", "class Forward : Range { " + body "Up" "start" "end" "#if !EXTRA\nn += start * end;\n#endif" + " }"
                      "A/A.csproj", project ""
                      "A/Range.cs", range
                      "B/B.csproj", project "<PropertyGroup><DefineConstants>$(DefineConstants);EXTRA</DefineConstants></PropertyGroup>"
                      "B/Range.cs", range
                      "B/Backward.cs", "class Backward : Range { " + body "Down" "end" "start" "n += end * start;" + " }" ]
                )
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 4) ""
            Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name)) [] "start and end are swapped"
        }
        test "a field of a partial type is the same field in a project that adds a part to it" {
            let body name a b = $"int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b}; return n; }}"
            let shared = sdkProject "<ItemGroup><Compile Include=\"../Shared/*.cs\" /></ItemGroup>"
            use tree =
                new TempTree (
                    [ "Shared/Range.cs", "partial class Range { protected int start = 1, end = 2; }"
                      "A/A.csproj", shared
                      "A/Range.cs", "partial class Range { }"
                      "A/Forward.cs", "class Forward : Range { " + body "Up" "start" "end" + " }"
                      "B/B.csproj", shared
                      "B/Backward.cs", "class Backward : Range { " + body "Down" "end" "start" + " }" ]
                )
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked) ([], 4) ""
            Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name)) [] "start and end are swapped"
        }
        test "fields generated for types of the same name in two projects are other fields" {
            let razor = "<Project Sdk=\"Microsoft.NET.Sdk.Razor\"><PropertyGroup><TargetFramework>net10.0</TargetFramework><RootNamespace>Shop</RootNamespace></PropertyGroup><ItemGroup><FrameworkReference Include=\"Microsoft.AspNetCore.App\" /></ItemGroup></Project>"
            let code name a b = $"namespace Shop;\npublic partial class Counter {{ int {name}(int[] xs) {{ var n = {a}; foreach (var x in xs) if (x > n) n += x * {b}; return n; }} }}"
            use tree =
                new TempTree (
                    [ for project, name, a, b in [ "A", "Up", "start", "end"; "B", "Down", "end", "start" ] do
                          $"{project}/{project}.csproj", razor
                          $"{project}/Counter.razor", "<p>text</p>\n@code {\n    int start = 1, end = 2;\n}\n"
                          $"{project}/Counter.razor.cs", code name a b ]
                )
            let r = analyzed true tree
            Check.equal (r.Semantic.Value.Failures, r.Semantic.Value.FilesChecked, r.Semantic.Value.FilesWithTypeErrors) ([], 2, 0) ""
            Check.equal (r.RepeatedBodies |> List.map (fun g -> g.Match, g.Definitions |> List.map _.Name)) [ FieldsRenamed, [ "Counter.Up"; "Counter.Down" ] ] "each project has a Counter of its own"
        }
        test "a C# project whose warnings are errors can be referenced from VB and F#" {
            let strict = "<PropertyGroup><TreatWarningsAsErrors>true</TreatWarningsAsErrors></PropertyGroup>"
            for options in [ strict; "<PropertyGroup><WarningsAsErrors>CS0618</WarningsAsErrors></PropertyGroup>" ] do
                use tree =
                    new TempTree (
                        [ "Lib/Lib.csproj", sdkProject options
                          "Lib/Shelf.cs", "[System.Obsolete(\"old\")] public class Old { }\npublic class Shelf : Old { public static void Take(ref int n) { n++; } public static bool Fresh(bool valid) => valid; }"
                          "Sharp/Sharp.fsproj", sdkProject ("<ItemGroup><Compile Include=\"Use.fs\" /></ItemGroup>" + referencing "Lib/Lib.csproj")
                          "Sharp/Use.fs", "module Use\nlet run () = Shelf.Fresh (valid = true)\n"
                          "App/App.vbproj", sdkProject (referencing "Lib/Lib.csproj")
                          "App/Use.vb", "Module Use\n    Sub Run()\n        Dim n = 0\n        Shelf.Take(n)\n    End Sub\nEnd Module\n" ]
                    )
                let s = (analyzed true tree).Semantic.Value
                Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 3, 0) options
        }
        test "a generator failing for a framework only an F# project uses is reported" {
            let several = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFrameworks>net9.0;net10.0</TargetFrameworks></PropertyGroup><ItemGroup Condition=\"'$(TargetFramework)' == 'net10.0'\"><Analyzer Include=\"../Missing.dll\" /></ItemGroup></Project>"
            use tree =
                new TempTree (
                    [ "Lib/Lib.csproj", several
                      "Lib/Shelf.cs", "public static class Shelf { public static bool Fresh(bool valid) => valid; }"
                      "App/App.fsproj", sdkProject ("<ItemGroup><Compile Include=\"Use.fs\" /></ItemGroup>" + referencing "Lib/Lib.csproj")
                      "App/Use.fs", "module Use\nlet run () = Shelf.Fresh (valid = true)\n" ]
                )
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage)) [ "Lib/Lib.csproj", SourceGeneration ] ""
        }
        test "an error a generator reports without throwing is reported" {
            let razor = "<Project Sdk=\"Microsoft.NET.Sdk.Razor\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup><ItemGroup><FrameworkReference Include=\"Microsoft.AspNetCore.App\" /></ItemGroup></Project>"
            use tree = new TempTree ([ "Shop/Shop.csproj", razor; "Shop/Counter.razor", "<p>text</p>\n@code {\n    int count;\n"; "Shop/Plain.cs", "class Plain { }" ])
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures |> List.map (fun f -> f.Project, f.Stage)) [ "Shop/Shop.csproj", SourceGeneration ] ""
            Check.stringStarts s.Failures.Head.Reason "Counter.razor(2): RZ1006: " "the block isn't closed"
            File.WriteAllText (Path.Combine (tree.Root, "Shop/.globalconfig"), "is_global = true\ndotnet_diagnostic.RZ1006.severity = none\n")
            Check.equal (analyzed true tree).Semantic.Value.Failures [] "switched off for the project"
        }
        test "an error a generator reports is left out where the code or its .editorconfig switches it off" {
            let project = "<Project Sdk=\"Microsoft.NET.Sdk\"><PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup><ItemGroup><FrameworkReference Include=\"Microsoft.AspNetCore.App\" /></ItemGroup></Project>"
            let log before = $"using Microsoft.Extensions.Logging;\nstatic partial class Log {{\n{before}\n    [LoggerMessage(EventId = 1, Level = LogLevel.Information, Message = \"a\")] static partial void _bad(ILogger logger);\n}}"
            use tree = new TempTree ([ "Shop/Shop.csproj", project; "Shop/Log.cs", log "" ])
            let write (name: string) (text: string) = File.WriteAllText (Path.Combine (tree.Root, name), text)
            let failures () = (analyzed true tree).Semantic.Value.Failures |> List.map (fun f -> f.Stage, f.Reason.Split(": ").[..1])
            Check.equal (failures ()) [ SourceGeneration, [| "Log.cs(4)"; "SYSLIB1001" |] ] "a logging method's name can't start with _"
            write "Shop/Log.cs" (log "#pragma warning disable SYSLIB1001")
            Check.equal (failures ()) [] "#pragma"
            write "Shop/Log.cs" (log "")
            write "Shop/.editorconfig" "root = true\n[*.cs]\ndotnet_diagnostic.SYSLIB1001.severity = none\n"
            Check.equal (failures ()) [] ".editorconfig"
        }
        test "a hint of a generator's that the project's settings make an error is no failure" {
            let regex = "using System.Text.RegularExpressions;\npartial class Code { [GeneratedRegex(@\"(a)\\1\", RegexOptions.IgnoreCase)] private static partial Regex Pattern(); }"
            use tree = new TempTree ([ "Shop/Shop.csproj", sdkProject ""; "Shop/Code.cs", regex; "Shop/.globalconfig", "is_global = true\ndotnet_diagnostic.SYSLIB1044.severity = error\n" ])
            let s = (analyzed true tree).Semantic.Value
            Check.equal (s.Failures, s.FilesChecked, s.FilesWithTypeErrors) ([], 1, 0) "the generator still adds Pattern's body"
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

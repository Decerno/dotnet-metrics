/// Property copy runs over generated bodies: a small model of a body, written
/// in C#, VB and F# in any of the spellings that mean the same, must give the
/// runs the rules give for the model.
module DotnetMetrics.Tests.CopyRunTests

open System
open FsCheck
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

type Language =
    | CSharp
    | VisualBasic
    | FSharp

/// What copies read or write. Fields are the current instance's.
type Object =
    | This
    | Param of string
    | Field of string

type Init =
    | Copied of string
    | Plain
    /// By a call on the object, or one it is handed to.
    | TakenFrom of Object

/// A statement's meaning, and a number that picks how it is written: 0 is
/// the plainest way.
type Statement = { Means: Meaning; Spelling: int }

and Meaning =
    | Copy of target: Object * source: Object * name: string
    /// Anything else, about the object if about any: reading it, changing it,
    /// putting another in its place, leaving the block.
    | Other of Object
    | Build of source: Object * Init list
    | Loop of Statement list
    | Branch of Statement list * Statement list
    /// A lambda or local function: run some other time, if at all.
    | Later of Statement list

/// Statements, and a number that picks what stands around them.
type Body = { Statements: Statement list; Around: int }

// --- the rules ------------------------------------------------------------

type Run = { From: string; To: string; Members: string list }

let private nameOf o =
    match o with
    | This -> "this"
    | Param name
    | Field name -> name

/// Does the copy put another object in the source's place?
let private replaces source name = source = Field name

/// The runs of one block: copies in a row between two objects, up to a
/// member the run has or a copy that replaces its source.
let private runsOf block =
    let finish open' =
        match open' with
        | Some (target, source, names) when List.length names >= 2 -> [ { From = nameOf source; To = nameOf target; Members = List.rev names } ]
        | _ -> []
    let step (found, open') s =
        match s.Means, open' with
        | Copy (t, f, name), Some (target, source, names) when t = target && f = source && not (List.contains name names) ->
            let grown = Some (t, f, name :: names)
            if t = This && replaces f name then found @ finish grown, None else found, grown
        | Copy (t, f, name), _ -> found @ finish open', (if t = This && replaces f name then None else Some (t, f, [ name ]))
        | _ -> found @ finish open', None
    let found, last = List.fold step ([], None) block
    found @ finish last

/// The runs an initializer makes: its copies, parted where a value it is
/// given may change their source.
let private runsBuilding source inits =
    let part (found, names) init =
        match init with
        | Copied name -> found, name :: names
        | TakenFrom o when o = source -> names :: found, []
        | _ -> found, names
    let found, last = List.fold part ([], []) inits
    [ for names in last :: found do
          if names.Length >= 2 then { From = nameOf source; To = "new"; Members = List.rev names } ]

let rec private expected block =
    [ yield! runsOf block
      for s in block do
          match s.Means with
          | Build (source, inits) -> yield! runsBuilding source inits
          | Loop inner
          | Later inner -> yield! expected inner
          | Branch (a, b) ->
              yield! expected a
              yield! expected b
          | _ -> () ]

// --- the spellings --------------------------------------------------------

/// Picks from lists by the digits of one number, 0 always the first.
type private Dial (number: int) =
    let mutable left = number
    member _.Pick (xs: 'a list) =
        let i = left % xs.Length
        left <- left / xs.Length
        xs[i]

let private indent (text: string) = "    " + text.Replace ("\n", "\n    ")
let private lines (xs: string list) = String.concat "\n" xs

module private Cs =
    let at (d: Dial) o =
        match o with
        | This -> d.Pick [ "this"; "base"; "(this)" ]
        | Param p -> d.Pick [ p; "@" + p; p + "!"; $"({p})" ]
        | Field f -> d.Pick [ f; "this." + f; $"this.{f}!"; $"({f})"; $"(this).{f}" ]

    let mem (d: Dial) o name =
        match o with
        | This when d.Pick [ true; false ] -> name
        | _ -> $"{at d o}.{name}"

    let value (d: Dial) o name =
        let plain = mem d o name
        match o with
        | This -> d.Pick [ plain; $"({plain})"; plain + "!"; $"{plain} ?? 0" ]
        | _ ->
            let maybe = $"{at d o}?.{name}"
            d.Pick [ plain; maybe; $"{maybe} ?? 0"; plain + "!"; $"({plain})"; $"({maybe}) ?? 0"; $"{plain} ?? default" ]

    let whole (d: Dial) o =
        match o with
        | This -> "this"
        | Param p -> d.Pick [ p; "@" + p ]
        | Field f -> d.Pick [ f; "this." + f ]

    let changed o (d: Dial) =
        match o with
        | This ->
            let z, reset, take = mem d This "Zinc", mem d This "Reset", mem d This "Take"
            [ $"{reset}();"; $"{z} = 0;"; $"{z} += 1;"; $"{z}++;"; $"var n = {take}();"; $"Console.WriteLine({take}());"; $"Util.Swap(ref {z});"; $"({z}, n) = (1, 2);"; $"await {take}();" ]
        | _ ->
            let r = at d o
            [ $"{r}.Reset();"; $"{r}.Zinc = 0;"; $"{r}.Zinc += 1;"; $"{r}.Zinc ??= 1;"; $"{r}.Zinc++;"; $"--{r}.Zinc;"; $"{r}.Inner.Zinc = 1;"; $"{r}.Items[0] = 1;"
              $"{r}.Items[0]++;"; $"{r}?.Reset();"; $"{r}.Inner.Reset();"; $"{r}?.Inner?.Reset();"; $"{r}.Items[0].Reset();"; $"{r}?.Items[0]?.Reset();"; $"{r}?[0].Reset();"
              $"{r}.Get<int>();"; $"var n = {r}.Take();"; $"n = {r}.Take();"; $"_ = {r}.Take();"; $"Console.WriteLine({r}.Take());"; $"Console.WriteLine($\"{{{r}.Take()}}\");"
              $"if ({r}.Take() > 0) {{ }}"; $"while ({r}.MoveNext()) {{ }}"; $"foreach (var i in {r}.Drain()) {{ }}"; $"using ({r}.Open()) {{ }}"; $"await {r}.SaveAsync();"
              $"await {r}.SaveAsync().ConfigureAwait(false);"; $"{r}.Take().Log();"; $"({r}.Zinc, n) = (1, 2);"; $"Util.Swap(ref {r}.Zinc);"; $"Util.Read(1, out {r}.Zinc);"
              $"{r}.Changed += Handler;"; $"((Store){r}).Reset();"; $"({r} as Store).Reset();"; $"{r}?.Zinc = 1;"; $"{r}.Changed -= Handler;"; $"if (!{r}.Ready() && go) {{ }}"; $"var n = checked({r}.Take());"; $"var n = from i in {r}.Drain() select i;"; $"int[] all = [{r}.Take()];" ]

    let read o (d: Dial) =
        let v = mem d o "Zinc"
        [ $"Console.WriteLine({v});"; $"var n = {v};"; $"n += {v};"; $"if ({v} > 0) {{ }}"; $"Console.WriteLine($\"{{{v}}}\");"; $"Console.WriteLine(nameof({v}));"; $"var n = nameof({v});"
          $"Util.Look(in {v});"; $"var n = new[] {{ {v} }};"; $"var n = {v} is 3;"; $"var n = {v} == 0 ? 1 : 2;"; $"var n = (int){v};"; $"var n = -{v};"; $"var n = {v} switch {{ _ => 1 }};"
          $"Console.WriteLine({whole d o});"; $"var n = typeof(Store) == {v};"; $"var n = new {{ {v} }};"; $"int[] all = [{v}];"; $"var n = all[{v}..^1];"; $"var n = default(int) + {v};"; $"ref var n = ref {v};" ]

    let replaced o d =
        let w = whole d o
        [ $"{w} = null;"; $"{w} = new Store();"; $"{w} ??= new Store();"; $"Util.Swap(ref {w});"; $"Util.Read(1, out {w});"; $"({w}, n) = (null, 1);"; $"(n, ({w}, m)) = (1, (null, 2));" ]

    let unrelated =
        [ "Console.WriteLine(1);"; "var n = 1;"; "n++;"; "n = m + 1;"; "const int k = 1;"; "(n, m) = (m, n);"; "clock.Tick();"; "clock?.Tick();"; "clock!.Tick();"; "clock.Items[0].Tick();"
          "await clock.TickAsync();"; "clock.Zinc = 1;"; "var n = new Thing { Zinc = 1 };"; "if (go) Console.WriteLine(2);"; "lock (gate) { Console.WriteLine(3); }"; "checked { n++; }"
          "Console.WriteLine(nameof(Console));"; "// said\nConsole.WriteLine(1);"; "var n = sizeof(int);"; "var n = new int[] { 1 };"; "var n = clock with { Zinc = 1 };"
          "Util.Read(1, out var n);"; ";"; "unchecked { n++; }"; "foreach (var (i, j) in all) { n++; }"; "while (go) { n++; break; }"; "foreach (var i in all) { if (go) continue; n++; }"; "switch (n) { case 1: goto default; default: n++; break; }" ]

    let jumped = [ "return;"; "if (go) return;"; "throw new Oops();"; "if (go) throw new Oops();"; "n = m ?? throw new Oops();"; "goto end;"; "if (go) { n++; return; }"; "yield return 1;"; "yield break;" ]

    let others o d =
        [ yield! unrelated
          yield! read o d
          yield! changed o d
          if o <> This then
              yield! replaced o d
              $"({whole d o}, u) = (u, null);"
          yield! jumped ]

    let built source inits (d: Dial) =
        let init x =
            match x with
            | Copied name -> $"{name} = {value d source name}"
            | Plain -> d.Pick [ "Plain = 1"; "Plain = n"; "Plain = new Thing { Zinc = 1 }"; "Plain = clock.Take()"; "[0] = 1" ]
            | TakenFrom o ->
                let call = $"""{mem d o "Take"}()"""
                let given = whole d o
                let taken = d.Pick [ call; $"Util.Take({given})"; $"new Thing({given})"; $"clock.Take(1, {given})"; $"({call}, 1)"; $"go ? {call} : 0"; $"Util.Take(clock).Then({given})" ]
                $"Taken = {taken}"
        let braces = inits |> List.map init |> String.concat ", "
        [ $"var made = new Thing {{ {braces} }};"; $"Thing made = new() {{ {braces} }};"; $"made = new Thing(1) {{ {braces} }};"; $"made.Add(new Thing {{ {braces} }});"
          $"var made = new Outer {{ Part = new Thing {{ {braces} }} }};"; $"var made = new[] {{ new Thing {{ {braces} }} }};" ]

    let block body = "{\n" + indent body + "\n}"

    let looped body =
        let b = block body
        [ $"foreach (var i in all)\n{b}"; $"for (var i = 0; i < 3; i++)\n{b}"; $"while (go)\n{b}"; $"do\n{b} while (go);"; $"lock (gate)\n{b}"; $"using (clock)\n{b}"; $"using (var file = Files.Open())\n{b}"
          $"if (go)\n{b}"; b; $"checked\n{b}"; $"unsafe\n{b}"; $"fixed (int* p = all)\n{b}" ]

    let branched a b =
        let a', b' = block a, block b
        [ $"if (go)\n{a'}\nelse\n{b'}"; $"try\n{a'}\ncatch\n{b'}"; $"try\n{a'}\nfinally\n{b'}"; $"switch (n)\n{{\n    case 1:\n{indent a}\n        break;\n    default:\n{indent b}\n        break;\n}}"
          $"if (go)\n{a'}\nelse if (n > 1)\n{b'}" ]

    let later body =
        let b = block body
        [ $"Action f = () =>\n{b};"; $"clock.Later(() =>\n{b});"; $"Action f = delegate\n{b};"; $"void Later()\n{b}"; $"clock.Changed += (a, b) =>\n{b};"; $"clock.Later(i =>\n{b});" ]

    let file around body =
        let method =
            match around % 4 with
            | 0 -> "void Fill(Store s, Store t, Store u, int n, int m, bool go, Thing made)\n" + block body
            | 1 -> "async Task Fill(Store s, Store t, Store u, int n, int m, bool go, Thing made)\n" + block $"using (clock)\n{block body}"
            | 2 -> "Home(Store s, Store t, Store u, int n, int m, bool go, Thing made)\n" + block body
            | _ -> "void Fill(Store @s, Store @t, Store @u, int @n, int m, bool go, Thing made) => Run(() =>\n" + block body + ");"
        "A.cs", "class Home : Root\n" + block ("Store store;\nStore Cache { get; set; }\nClock clock;\nint Alpha, Beta, Gamma, Delta;\n" + method)

module private Vb =
    /// inside is what a With around the code names.
    let at (d: Dial) inside o =
        match o with
        | This -> d.Pick [ "Me"; "MyBase"; "MyClass" ]
        | o when Some o = inside && d.Pick [ true; false ] -> ""
        | Param p -> d.Pick [ p; p.ToUpperInvariant (); $"[{p}]" ]
        | Field f -> d.Pick [ f; "Me." + f; f.ToUpperInvariant (); "MyClass." + f ]

    let mem (d: Dial) inside o (name: string) =
        match o with
        | This when d.Pick [ true; false ] -> d.Pick [ name; name.ToLowerInvariant () ]
        | _ -> $"{at d inside o}.{d.Pick [ name; name.ToLowerInvariant () ]}"

    let value (d: Dial) inside o name =
        let plain = mem d inside o name
        match o with
        | This -> d.Pick [ plain; $"({plain})"; $"If({plain}, 0)" ]
        | _ ->
            let maybe = $"{at d None o}?.{name}"
            d.Pick [ plain; maybe; $"If({maybe}, 0)"; $"({plain})"; $"If({plain}, 0)"; $"If({maybe}, Nothing)" ]

    let whole (d: Dial) o =
        match o with
        | This -> "Me"
        | Param p -> d.Pick [ p; p.ToUpperInvariant () ]
        | Field f -> d.Pick [ f; "Me." + f ]

    let changed inside o (d: Dial) =
        match o with
        | This ->
            let z, reset, take = mem d None This "Zinc", mem d None This "Reset", mem d None This "Take"
            [ $"{reset}()"; $"{z} = 0"; $"{z} += 1"; $"Dim n = {take}()"; $"Console.WriteLine({take}())"; $"Call {reset}()"; $"Util.Swap({z})" ]
        | _ ->
            let r = at d inside o
            [ $"{r}.Reset()"; $"{r}.Zinc = 0"; $"{r}.Zinc += 1"; $"{r}.Inner.Zinc = 1"; $"{r}.Items(0) = 1"; $"{r}.Items(0) += 1"; $"{r}.Reset"
              if r <> "" then
                  yield! [ $"{r}?.Reset()"; $"{r}?.Inner?.Reset()"; $"{r}?.Items(0).Reset()" ]
              $"{r}.Inner.Reset()"; $"{r}.Items(0).Reset()"; $"{r}.Get(Of Integer)()"; $"Dim n = {r}.Take()"; $"n = {r}.Take()"; $"Console.WriteLine({r}.Take())"; $"Console.WriteLine($\"{{{r}.Take()}}\")"
              $"If {r}.Take() > 0 Then Console.WriteLine(1)"; $"While {r}.MoveNext()\nEnd While"; $"For Each i In {r}.Drain()\nNext"; $"Using {r}.Open()\nEnd Using"; $"Call {r}.Reset()"
              $"Util.Swap({r}.Zinc)"; $"Await {r}.SaveAsync()"; $"{r}.Take().Log()"; $"DirectCast({r}.Take(), Store).Log()"; $"{r}!Zinc = 1"; $"ReDim {r}.Items(3)"; $"ReDim Preserve {r}.Items(3)"; $"Erase {r}.Items"
              $"AddHandler {r}.Changed, AddressOf Later"; $"RemoveHandler {r}.Changed, AddressOf Later"; $"Dim n = From i In {r}.Drain() Select i"; $"Dim n = Not {r}.Ready()"
              if r <> "" then
                  yield! [ $"DirectCast({r}, Store).Reset()"; $"CType({r}, Store).Reset()"; $"TryCast({r}, Store).Reset()" ] ]

    let read inside o (d: Dial) =
        let v = mem d inside o "Zinc"
        [ $"Console.WriteLine({v})"; $"Dim n = {v}"; $"n += {v}"; $"If {v} > 0 Then Console.WriteLine(1)"; $"Console.WriteLine($\"{{{v}}}\")"; $"Dim n = NameOf({v})"; $"Dim n = CInt({v})"; $"Util.Look({v})"
          $"Dim n = {{ {v} }}"; $"Dim n = If({v} = 0, 1, 2)"; $"Console.WriteLine({whole d o})"
          $"Dim n = New With {{ {v} }}"; $"Dim n = ({v}, 1)"; $"Dim n = New Integer() {{ {v} }}"; $"Dim n = TypeOf {whole d o} Is Store"; $"Dim n = GetType(Store) Is {v}"
          if o <> This then $"""Console.WriteLine({mem d inside o "Items"}(0))""" ]

    let replaced o d =
        let w = whole d o
        [ $"{w} = Nothing"; $"{w} = New Store()"; $"Util.Swap({w})" ]

    let unrelated =
        [ "Console.WriteLine(1)"; "Dim n = 1"; "n += 1"; "clock.Tick()"; "clock?.Tick()"; "clock.Zinc = 1"; "clock.Items(0) = 1"; "Await clock.TickAsync()"; "Dim n = New Thing With {.Zinc = 1}"
          "If go Then Console.WriteLine(2)"; "SyncLock gate\nConsole.WriteLine(3)\nEnd SyncLock"; "' said\nConsole.WriteLine(1)"; "Const k = 1"; "Dim n(3) As Integer"; "ReDim n(3)"; "Erase n"; "Dim f = Function(i) i + 1"; "RaiseEvent Done()"
          "While go\nExit While\nEnd While"; "For Each i In all\nIf go Then Continue For\nn += 1\nNext"; "Do\nExit Do\nLoop"; "Select Case n\nCase 1\nExit Select\nEnd Select" ]

    let jumped = [ "Return"; "If go Then Return"; "Throw New Oops()"; "If go Then Throw New Oops()"; "If go Then Exit Sub"; "GoTo done"; "End"; "On Error Resume Next"; "If go Then\nn += 1\nReturn\nEnd If" ]

    let others inside o d =
        [ yield! unrelated
          yield! read inside o d
          yield! changed inside o d
          if o <> This then yield! replaced o d
          yield! jumped ]

    let built source inits (d: Dial) =
        let init x =
            match x with
            | Copied name -> $".{name} = {value d None source name}"
            | Plain -> d.Pick [ ".Plain = 1"; ".Plain = n"; ".Plain = New Thing With {.Zinc = 1}"; ".Plain = clock.Take()" ]
            | TakenFrom o ->
                let call = $"""{mem d None o "Take"}()"""
                let given = whole d o
                let taken = d.Pick [ call; $"Util.Look({given})"; $"New Thing({given})"; $"clock.Take(1, {given})"; $"({call}, 1)"; $"If(go, {call}, 0)" ]
                $".Taken = {taken}"
        let braces = inits |> List.map init |> String.concat ", "
        [ $"Dim made = New Thing With {{{braces}}}"; $"Dim made As New Thing With {{{braces}}}"; $"made = New Thing(1) With {{{braces}}}"; $"made.Add(New Thing With {{{braces}}})"
          $"Dim made = New Outer With {{.Part = New Thing With {{{braces}}}}}" ]

    let looped b =
        [ $"For Each i In all\n{b}\nNext"; $"For i = 1 To 3\n{b}\nNext"; $"While go\n{b}\nEnd While"; $"Do While go\n{b}\nLoop"; $"Do\n{b}\nLoop While go"; $"SyncLock gate\n{b}\nEnd SyncLock"
          $"Using clock\n{b}\nEnd Using"; $"If go Then\n{b}\nEnd If" ]

    let branched a b =
        [ $"If go Then\n{a}\nElse\n{b}\nEnd If"; $"Try\n{a}\nCatch\n{b}\nEnd Try"; $"Try\n{a}\nFinally\n{b}\nEnd Try"; $"Select Case n\nCase 1\n{a}\nCase Else\n{b}\nEnd Select"; $"If go Then\n{a}\nElseIf n > 1 Then\n{b}\nEnd If" ]

    let later b = [ $"Dim f = Sub()\n{b}\nEnd Sub"; $"clock.Later(Sub()\n{b}\nEnd Sub)"; $"AddHandler clock.Changed, Sub()\n{b}\nEnd Sub" ]

    let objects = [ Param "s"; Param "t"; Field "store"; Field "Cache" ]

    /// What the With around a body names, if one stands there.
    let inside around = if around % 6 = 0 || around % 6 > objects.Length then None else Some objects[around % 6 - 1]

    let file around body =
        let body = match inside around with Some o -> $"With {whole (Dial (around / 6)) o}\n{body}\nEnd With" | None -> body
        "A.vb",
        lines
            [ "Class Store\nPublic Property Items As Integer()\nPublic Property Zinc As Integer\nEnd Class"
              "Class Util\nShared Sub Swap(ByRef o As Object)\nEnd Sub\nShared Sub Look(ByVal o As Object)\nEnd Sub\nEnd Class"
              "Class Home\nInherits Root\nPrivate store As Store\nPrivate clock As Clock\nProperty Cache As Store\nProperty Zinc As Integer"
              "Async Sub Fill(s As Store, t As Store, u As Store, n As Integer, m As Integer, go As Boolean, made As Thing)"
              body
              "End Sub\nEnd Class" ]

module private Fs =
    let at (d: Dial) o =
        match o with
        | This -> d.Pick [ "x"; "base"; "(x)" ]
        | Param p -> d.Pick [ p; $"``{p}``"; $"({p})" ]
        | Field "Cache" -> d.Pick [ "x.Cache"; "(x.Cache)" ]
        | Field f -> d.Pick [ f; $"({f})" ]

    let mem (d: Dial) o name = $"{at d o}.{name}"

    let value (d: Dial) o name =
        let plain = mem d o name
        d.Pick [ plain; $"({plain})" ]

    let changed o (d: Dial) =
        let r = at d o
        match o with
        | This -> [ $"{r}.Reset ()"; $"{r}.Zinc <- 0"; $"{r}.Reset()"; $"{r}.Take () |> ignore"; $"let n = {r}.Take ()"; "zed <- 0" ]
        | _ ->
            [ $"{r}.Reset ()"; $"{r}.Zinc <- 0"; $"{r}.Reset()"; $"{r}.Zinc <- {r}.Zinc + 1"; $"{r}.Inner.Zinc <- 1"; $"{r}.Items.[0] <- 1"; $"{r}.Items[0] <- 1"; $"{r}.Inner.Reset ()"; $"{r}.Items.[0].Reset ()"
              $"{r}.Items[0].Reset ()"; $"{r}.Get<int> ()"; $"{r}.Take () |> ignore"; $"ignore ({r}.Take ())"; $"let n = {r}.Take ()"; $"let _ = {r}.Take ()"; $"use n = {r}.Open ()"; $"if {r}.Take () > 0 then ()"
              $"printfn \"%%d\" ({r}.Take ())"; $"printfn $\"{{{r}.Take ()}}\""; $"1 |> {r}.Put"; $"{r}.Put <| 1"; $"1 |> {r}.Put |> ignore"; $"for i in {r}.Drain () do ()"; $"while {r}.MoveNext () do ()"
              $"{r}.Take().Log ()"; $"({r} :?> Store).Reset ()"; $"do {r}.Reset ()"; $"match {r}.Take () with _ -> ()"; $"let n = lazy ({r}.Take ())"; $"let n = ({r}.Take (), 1)"; $"let n = [| {r}.Take () |]"; $"let n = {r}.Take () :> obj"; $"do! {r}.SaveAsync ()"; $"({r} : Store).Reset ()"; $"Util.Swap (&{r}.Zinc)"; $"match! {r}.TakeAsync () with _ -> ()" ]

    let read o (d: Dial) =
        let v = mem d o "Zinc"
        [ $"printfn \"%%d\" {v}"; $"let n = {v}"; $"ignore {v}"; $"{v} |> ignore"; $"if {v} > 0 then ()"; $"printfn $\"{{{v}}}\""; $"let n = nameof {v}"; $"let n = [ {v} ]"; $"match {v} with _ -> ()"; $"n <- {v}"; $"if {v} :? int then ()"; $"ignore ({v} : int)" ]

    let replaced o =
        match o with
        | Field "Cache" -> [ "x.Cache <- null"; "x.Cache <- Store ()" ]
        | o -> [ $"{nameOf o} <- null"; $"{nameOf o} <- Store ()" ]

    let unrelated =
        [ "printfn \"said\""; "let n = 1"; "n <- n + 1"; "clock.Tick ()"; "clock.Zinc <- 1"; "if go then printfn \"said\""; "let add a = a + 1"; "let a, b = 1, 2"; "clock.Take () |> ignore"; "let n = { Zinc = 1 }"
          "// said\nprintfn \"said\""; "let mutable n = 1"; "()"; "use file = Files.Open ()"; "assert go"; "let f = function 1 -> 2 | _ -> 3"; "let f = _.Zinc"; "let n = lazy 1"; "let n = fst (n, m)"; "let n = {| Zinc = 1 |}"; "n <- all[1..]"; "n <- all[^1]"; "let n = []"; "let n: int = downcast m"; "clock.Items.[0] <- 1" ]

    let others o d =
        [ yield! unrelated
          yield! read o d
          yield! changed o d
          if o <> This then yield! replaced o ]

    let built source inits (d: Dial) =
        let given =
            inits
            |> List.map (fun x ->
                match x with
                | Copied name -> $"{name} = {value d source name}"
                | Plain -> d.Pick [ "Plain = 1"; "Plain = n"; "Plain = clock.Take ()" ]
                | TakenFrom o ->
                    let call = $"""{mem d o "Take"} ()"""
                    let given = if o = This then d.Pick [ "x"; "(x)" ] else at d o
                    let taken = d.Pick [ call; $"Util.Take {given}"; $"Util.Take ({given})"; $"new Thing ({given})"; $"clock.Take (1, {given})"; $"({given} |> Util.Take)"; $"({call}, 1)"; $"(if go then {call} else 0)"; $"Util.Take 1 {given}" ]
                    $"Taken = {taken}")
        let record, args = String.concat "; " given, String.concat ", " given
        [ $"let made = {{ {record} }}"; $"let made = Thing ({args})"; $"let made = new Thing ({args})"; $"ignore {{ {record} }}"; $"made.Add {{ {record} }}"; $"let made = Some (Thing ({args}))"
          $"let made = {{ made with {record} }}"; $"let made = {{\n    {lines (List.map (indent >> _.TrimStart()) given |> List.mapi (fun i g -> if i = 0 then g else indent g))}\n}}" ]

    let looped body =
        let b = indent body
        [ $"for i in all do\n{b}"; $"for i in 1 .. 3 do\n{b}"; $"for i = 1 to 3 do\n{b}"; $"while go do\n{b}"; $"while! go do\n{b}"; $"if go then\n{b}" ]

    let branched a b =
        let a, b = indent a, indent b
        [ $"if go then\n{a}\nelse\n{b}"; $"match n with\n| 1 ->\n{a}\n| _ ->\n{b}"; $"try\n{a}\nwith _ ->\n{b}"; $"try\n{a}\nfinally\n{b}"; $"if go then\n{a}\nelif n > 1 then\n{b}" ]

    let later body =
        let b = indent body
        [ $"let later () =\n{b}"; $"clock.Later (fun () ->\n{b})"; $"let later = fun () ->\n{b}"; $"all |> List.iter (fun i ->\n{b})"; $"lock gate (fun () ->\n{b})" ]

    /// A block can't end in a let.
    let block (statements: string list) =
        let binds (s: string) = [ "let "; "use " ] |> List.exists (s.StartsWith: string -> bool)
        match List.tryLast statements with
        | Some last when not (binds last) -> lines statements
        | _ -> lines (statements @ [ "()" ])

    let file around body =
        let body =
            match around % 4 with
            | 0 -> body
            | 1 -> $"task {{\n{indent body}\n}}"
            | 2 -> $"let k = 1\n{body}"
            | _ -> $"async {{\n{indent body}\n}}"
        "A.fs",
        "module A\ntype Thing () =\n    member val Alpha = 0 with get, set\n"
        + "type Home () =\n    inherit Root ()\n    let mutable store = Store ()\n    let mutable zed = 0\n    member val Cache = Store () with get, set\n    member val Zinc = 0 with get, set\n"
        + "    member val Alpha = 0 with get, set\n    member val Beta = 0 with get, set\n    member val Gamma = 0 with get, set\n    member val Delta = 0 with get, set\n"
        + "    member x.Fill (s: Store, t: Store, u: Store, n: int, m: int, go: bool, clock: Clock) =\n"
        + indent (indent body) + "\n"

/// How many spellings the part of a number that picks a way tells apart: more
/// than any meaning has.
let private wayDigits = 256

/// A statement as a language writes it, in every way it can be picked.
let rec private written language around (s: Statement) =
    let inside = match language with VisualBasic -> Vb.inside around | _ -> None
    let block = blockText language around
    let d = Dial s.Spelling
    // which of the ways, picked first, so that the rest of the digits spell the names in it
    match language, s.Means with
    | CSharp, Copy (t, f, name) -> $"{Cs.mem d t name} = {Cs.value d f name};"
    | VisualBasic, Copy (t, f, name) -> $"{Vb.mem d inside t name} = {Vb.value d inside f name}"
    | FSharp, Copy (t, f, name) -> $"{Fs.mem d t name} <- {Fs.value d f name}"
    | _, means ->
        // the names are spelled after the way is known, by the digits it leaves
        let ways: Dial -> string list =
            match language, means with
            | CSharp, Other o -> Cs.others o
            | CSharp, Build (source, inits) -> Cs.built source inits
            | CSharp, Loop inner -> fun _ -> Cs.looped (block inner)
            | CSharp, Branch (a, b) -> fun _ -> Cs.branched (block a) (block b)
            | CSharp, Later inner -> fun _ -> Cs.later (block inner)
            | VisualBasic, Other o -> Vb.others inside o
            | VisualBasic, Build (source, inits) -> Vb.built source inits
            | VisualBasic, Loop inner -> fun _ -> Vb.looped (block inner)
            | VisualBasic, Branch (a, b) -> fun _ -> Vb.branched (block a) (block b)
            | VisualBasic, Later inner -> fun _ -> Vb.later (block inner)
            | FSharp, Other o -> Fs.others o
            | FSharp, Build (source, inits) -> Fs.built source inits
            | FSharp, Loop inner -> fun _ -> Fs.looped (block inner)
            | FSharp, Branch (a, b) -> fun _ -> Fs.branched (block a) (block b)
            | FSharp, Later inner -> fun _ -> Fs.later (block inner)
            | _ -> failwithf "%A can't say %A" language means
        // VB leaves out some ways by how a name is spelled, so the pick is by share, not index
        let way, names = s.Spelling % wayDigits, s.Spelling / wayDigits
        let all = ways (Dial names)
        all[way % all.Length]

and private blockText language around (statements: Statement list) =
    let texts = statements |> List.map (written language around)
    match language with
    | FSharp -> Fs.block texts
    | _ -> lines texts

let source language (body: Body) =
    let text = blockText language body.Around body.Statements
    match language with
    | CSharp -> Cs.file body.Around text
    | VisualBasic -> Vb.file body.Around text
    | FSharp -> Fs.file body.Around text

// --- the check ------------------------------------------------------------

let private found language (path, text) =
    let named r =
        match r with
        | Self -> "this"
        | Named name when language = VisualBasic -> name.ToLowerInvariant ()
        | Named name -> name
        | Created _ -> "new"
    let r = Core.analyzeFiles [ path, text ] { Core.defaultOptions with Abstractions = false }
    if not r.Errors.IsEmpty then failtestf "not read: %A\n%s" r.Errors text
    r.PropertyRuns |> List.map (fun (_, run) -> { Run.From = named run.Source; To = named run.Target; Members = run.Members })

let private lowered (r: Run) : Run = { r with From = r.From.ToLowerInvariant (); To = r.To.ToLowerInvariant (); Members = r.Members |> List.map _.ToLowerInvariant() }

/// What is wrong with the runs found in a body as the language writes it.
let problem language body =
    let path, text = source language body
    let expected = expected body.Statements |> List.map lowered |> List.sort
    let actual = found language (path, text) |> List.map lowered |> List.sort
    if expected = actual then None else Some $"expected %A{expected}\nfound %A{actual}\nin\n{text}"

// --- the generator --------------------------------------------------------

let private names = [ "Alpha"; "Beta"; "Gamma"; "Delta"; "Cache" ]
let private object = Gen.elements [ Param "s"; Param "t"; Param "s"; Param "t"; Param "u"; This; Field "store"; Field "Cache" ]
let private spelling = Gen.frequency [ 1, Gen.constant 0; 3, Gen.choose (0, 1 <<< 28) ]

/// Most statements are about the one pair of objects the body is about.
let private meaning (target, source) statements =
    let either = Gen.oneof [ Gen.elements [ target; source ]; object ]
    let init = Gen.frequency [ 5, Gen.map Copied (Gen.elements names); 1, Gen.constant Plain; 2, Gen.map TakenFrom either ]
    let distinctCopies = List.distinctBy (function Copied name -> name | Plain -> "Plain" | TakenFrom _ -> "Taken")
    Gen.frequency
        [ 12, Gen.map (fun name -> Copy (target, source, name)) (Gen.elements names)
          2, Gen.map2 (fun (a, b) name -> Copy (a, b, name)) (Gen.two either |> Gen.filter (fun (a, b) -> a <> b)) (Gen.elements names)
          6, Gen.map Other either
          2, Gen.map2 (fun o inits -> Build (o, distinctCopies inits)) either (Gen.nonEmptyListOf init |> Gen.resize 6)
          2, Gen.map Loop statements
          2, Gen.map2 (fun a b -> Branch (a, b)) statements statements
          1, Gen.map Later statements ]

let rec private statements pair depth =
    let inner = if depth = 0 then Gen.constant [] else statements pair (depth - 1)
    gen {
        let! count = Gen.choose (1, 2 + 2 * depth)
        return! Gen.listOfLength count (Gen.map2 (fun means spelling -> { Means = means; Spelling = spelling }) (meaning pair inner) spelling)
    }

let private bodies =
    gen {
        let! pair = Gen.two object |> Gen.filter (fun (a, b) -> a <> b)
        let! around = Gen.frequency [ 1, Gen.constant 0; 2, Gen.choose (0, 100) ]
        let! statements = statements pair 2
        return { Statements = statements; Around = around }
    }

/// Fewer statements first, then plainer ones.
let rec private smaller (block: Statement list) : Statement list seq =
    seq {
        for i in 0 .. block.Length - 1 do
            let before, s, after = List.take i block, block[i], List.skip (i + 1) block
            yield before @ after
            match s.Means with
            | Loop b
            | Later b ->
                yield before @ b @ after
                for b' in smaller b -> before @ [ { s with Means = (match s.Means with Loop _ -> Loop b' | _ -> Later b') } ] @ after
            | Branch (a, b) ->
                yield before @ a @ after
                yield before @ b @ after
                for a' in smaller a -> before @ [ { s with Means = Branch (a', b) } ] @ after
                for b' in smaller b -> before @ [ { s with Means = Branch (a, b') } ] @ after
            | Build (o, inits) when inits.Length > 1 ->
                for k in 0 .. inits.Length - 1 -> before @ [ { s with Means = Build (o, List.removeAt k inits) } ] @ after
            | _ -> ()
            for plainer in List.distinct [ 0; s.Spelling % wayDigits; s.Spelling / wayDigits * wayDigits; s.Spelling / 2 ] do
                if plainer < s.Spelling then yield before @ [ { s with Spelling = plainer } ] @ after
    }

type Bodies =
    static member Body () =
        Arb.fromGenShrink (bodies, fun body ->
            seq {
                if body.Around <> 0 then yield { body with Around = 0 }
                for block in smaller body.Statements -> { body with Statements = block }
            })

// --- what the spellings leave out -----------------------------------------

let private roslynTypes (root: Microsoft.CodeAnalysis.SyntaxNode) = root.DescendantNodes () |> Seq.map _.GetType().Name

let private checker = lazy (FSharp.Compiler.CodeAnalysis.FSharpChecker.Create ())

/// How to read a value's F# expression case, or "", and what it holds.
let private makeReader (t: Type) : objnull -> string * objnull array =
    if Reflection.FSharpType.IsTuple t then
        let read = Reflection.FSharpValue.PreComputeTupleReader t
        fun o -> "", read o
    elif t.Namespace <> "System" && Reflection.FSharpType.IsUnion t then
        let isExpr = typeof<FSharp.Compiler.Syntax.SynExpr>.IsAssignableFrom t
        let tag = Reflection.FSharpValue.PreComputeUnionTagReader t
        let cases = Reflection.FSharpType.GetUnionCases t |> Array.map (fun c -> (if isExpr then c.Name else ""), Reflection.FSharpValue.PreComputeUnionReader c)
        fun o ->
            let name, read = cases[tag o]
            name, read o
    else fun _ -> "", [||]

let private readers = Collections.Generic.Dictionary<Type, objnull -> string * objnull array> ()

let private readerOf t =
    if not (readers.ContainsKey t) then readers[t] <- makeReader t
    readers[t]

/// The F# expression cases anywhere under o.
let rec private exprCases (o: objnull) : string seq =
    seq {
        match o with
        | null
        | :? string -> ()
        | :? Collections.IEnumerable as xs -> for x in xs do yield! exprCases x
        | _ ->
            let case, held = readerOf (o.GetType ()) o
            if case <> "" then yield case
            for x in held do yield! exprCases x
    }

/// The types of node a file's syntax tree holds.
let private nodeTypes language (path, text: string) : string seq =
    match language with
    | CSharp -> roslynTypes ((Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText text).GetRoot ())
    | VisualBasic -> roslynTypes ((Microsoft.CodeAnalysis.VisualBasic.VisualBasicSyntaxTree.ParseText text).GetRoot ())
    | FSharp ->
        let options = { FSharp.Compiler.CodeAnalysis.FSharpParsingOptions.Default with SourceFiles = [| path |] }
        let parsed = checker.Value.ParseFile (path, FSharp.Compiler.Text.SourceText.ofString text, options) |> Async.RunSynchronously
        exprCases parsed.ParseTree

/// Every type of expression and statement a language's syntax tree can hold.
let private allTypes language =
    let under (bases: Type list) =
        bases.Head.Assembly.GetTypes ()
        |> Seq.filter (fun t -> t.IsPublic && not t.IsAbstract && bases |> List.exists (fun b -> b.IsAssignableFrom t))
        |> Seq.map _.Name
        |> Set.ofSeq
    match language with
    | CSharp -> under [ typeof<Microsoft.CodeAnalysis.CSharp.Syntax.ExpressionSyntax>; typeof<Microsoft.CodeAnalysis.CSharp.Syntax.StatementSyntax> ]
    | VisualBasic -> under [ typeof<Microsoft.CodeAnalysis.VisualBasic.Syntax.ExpressionSyntax>; typeof<Microsoft.CodeAnalysis.VisualBasic.Syntax.ExecutableStatementSyntax> ]
    | FSharp -> Reflection.FSharpType.GetUnionCases typeof<FSharp.Compiler.Syntax.SynExpr> |> Seq.map _.Name |> Set.ofSeq

/// The types no spelling has, so that a reviewer needn't guess, and a new one is noticed.
let private leftOut language =
    let words (s: string) = s.Split ([| ' '; '\n' |], StringSplitOptions.RemoveEmptyEntries)
    let suffixed suffix s = words s |> Array.map (fun w -> w + suffix)
    match language with
    | CSharp ->
        suffixed "Syntax" "AliasQualifiedName FunctionPointerType NullableType OmittedTypeArgument QualifiedName RefTypeExpression ScopedType TupleType" // types
        |> Array.append (suffixed "ExpressionSyntax" "Field ImplicitStackAllocArrayCreation MakeRef RefValue StackAllocArrayCreation") // field in accessors, and unsafe code
        |> Array.append [| "LabeledStatementSyntax" |] // a goto's target: the copy after it is not seen
    | VisualBasic ->
        suffixed "Syntax" "GlobalName NullableType QualifiedName TupleType" // types
        |> Array.append (suffixed "Syntax" "CrefOperatorReference QualifiedCrefOperatorReference KeywordEventContainer WithEventsEventContainer WithEventsPropertyEventContainer") // in headers and comments
        |> Array.append (suffixed "Syntax" "FunctionAggregation GroupAggregation YieldStatement LabelStatement") // in queries, iterators, and a GoTo's target
        |> Array.append (suffixed "Syntax" "ErrorStatement MidExpression OnErrorGoToStatement PrintStatement ResumeStatement") // left from VB 6
        |> Array.append (suffixed "Syntax" "GetXmlNamespaceExpression XmlAttribute XmlBracketedName XmlCDataSection XmlComment XmlCrefAttribute XmlDocument XmlElementEndTag XmlElementStartTag XmlElement XmlEmbeddedExpression XmlEmptyElement XmlMemberAccessExpression XmlNameAttribute XmlName XmlPrefixName XmlProcessingInstruction XmlString XmlText")
    | FSharp ->
        words "ArbitraryAfterError DiscardAfterMissingQualificationAfterDot FromParseError DebugPoint" // errors and the compiler's own
        |> Array.append (words "LibraryOnlyILAssembly LibraryOnlyStaticOptimization LibraryOnlyUnionCaseFieldGet LibraryOnlyUnionCaseFieldSet") // in FSharp.Core
        |> Array.append (words "Dynamic Fixed ImplicitZero InferredUpcast JoinIn Quote SequentialOrImplicitYield TraitCall Typar YieldOrReturn YieldOrReturnFrom") // values, generic code and builders
        |> Array.append (words "ObjExpr Set") // an object's methods, and assigning to a call
    |> Set.ofArray

let private notWritten language =
    let count = if language = FSharp then 500 else 1500
    let written = Gen.eval 30 (Random.StdGen (20261224, 1)) (Gen.listOfLength count bodies) |> Seq.collect (source language >> nodeTypes language) |> Set.ofSeq
    allTypes language - written

/// 500 bodies from one seed, so that a run fails or passes for the code and not
/// the day, or as many new ones as GENERATED_CASES asks for.
let private config =
    let cases, seed =
        match Environment.GetEnvironmentVariable "GENERATED_CASES" with
        | null
        | "" -> 500, Some (Random.StdGen (20261224, 1))
        | n -> int n, None
    { Config.QuickThrowOnFailure with MaxTest = cases; Arbitrary = [ typeof<Bodies> ]; Replay = seed }

[<Tests>]
let tests =
    testList "property copy runs, generated" [
        for language in [ CSharp; VisualBasic; FSharp ] do
            testPropertyWithConfig config $"{language} bodies give the runs the rules give, however they are spelled" (fun body ->
                problem language body |> Option.iter (failtestf "%s"))
        for language in [ CSharp; VisualBasic; FSharp ] do
            testCase $"{language} spellings have every type of expression and statement but those left out" (fun () ->
                Check.equal (notWritten language) (leftOut language) "")
    ]

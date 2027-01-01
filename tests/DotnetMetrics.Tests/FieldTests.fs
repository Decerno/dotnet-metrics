/// Which names of a body are fields of its type, over bodies made from a
/// grammar of what declares and reads names, and how bodies group by them. A
/// body is made with what each name stands for, then written in each language.
module DotnetMetrics.Tests.FieldTests

open System
open System.Collections.Generic
open Fuchu
open FsCheck
open DotnetMetrics
open DotnetMetrics.Tests.Support

type Language =
    | CSharp
    | VisualBasic
    | FSharp

/// The names bodies draw from: two fields by name, two members, and one the
/// type doesn't have.
type Name =
    | Port
    | Spare
    | Output
    | Target
    | Missing

type Read =
    | Bare of Name
    | OfSelf of Name
    | OfOther of Name
    /// Written @port, [PORT] or in double backticks.
    | Escaped of Name

type Statement =
    | Reads of Read
    /// A block that declares a name first.
    | Declares of Name * Statement list
    | Loop of Name * Statement list
    | Lambda of Name * Read
    /// F#'s let self = other; elsewhere a plain block.
    | Rebinds of Statement list
    /// A local function with a parameter, a unit of its own; VB has none.
    | Helper of Name * Statement list
    | InType of Name
    /// The outer type of a qualified one.
    | InPath of Name
    | InLabel of Name
    /// Another object's member, read by F#'s _.Name or a C# property pattern.
    | OfEach of Name
    /// A query that declares a name by its into, and then reads.
    | Query of Name * Read

/// Split parts the type's fields from the body, by a partial type or as F# can.
/// F#'s Nameless member calls itself _.
type Body = { Parameter: Name; Statements: Statement list; Split: bool; Nameless: bool }

let private text name =
    match name with
    | Port -> "port"
    | Spare -> "spare"
    | Output -> "Output"
    | Target -> "Target"
    | Missing -> "missing"

let private pool = [ Port; Spare; Output; Target; Missing ]
let private texts = pool |> List.map text |> Set.ofList

let private isField language bare name =
    match language with
    | FSharp -> if bare then name = Port || name = Spare else name = Output || name = Target
    | _ -> name <> Missing

/// Source, and each unit's names of the pool in order, with whether each is a field.
type private Writer () =
    let source = Text.StringBuilder ()
    let units = Dictionary<string, ResizeArray<string * bool>> ()
    let selves = Dictionary<string, int> ()
    let mutable helpers = 0
    member _.Line depth (line: string) = source.Append(' ', 4 * depth).Append(line).Append '\n' |> ignore
    member _.Note unit name field =
        if not (units.ContainsKey unit) then units[unit] <- ResizeArray ()
        units[unit].Add (text name, field)
    member _.NoteSelf unit = selves[unit] <- selves.GetValueOrDefault unit + 1
    member _.NewHelper () =
        helpers <- helpers + 1
        $"go{helpers}"
    member _.Source = string source
    member _.Units = [ for KeyValue (unit, names) in units -> unit, List.ofSeq names, selves.GetValueOrDefault unit ]

let private write language (body: Body) =
    let w = Writer ()
    let line = w.Line
    /// Writes and notes a read where the names of env hide fields, and selfHidden says self is rebound.
    let readBy unit selfHidden (env: Set<Name>) r =
        let bare name = isField language true name && not (env.Contains name)
        let note name field = w.Note unit name field
        let written name =
            match language with
            | CSharp -> "@" + text name
            | VisualBasic -> "[" + (text name).ToUpperInvariant () + "]"
            | FSharp -> "``" + text name + "``"
        match r with
        | Bare name ->
            note name (bare name)
            text name
        | Escaped name ->
            note name (bare name)
            written name
        | OfSelf name ->
            let field = isField language false name && not selfHidden
            note name field
            if field then w.NoteSelf unit
            (match language with CSharp -> "this." | VisualBasic -> "Me." | FSharp -> "self.") + text name
        | OfOther name ->
            note name false
            "other." + text name
    let rec statement unit env selfHidden depth s =
        let inner names statements depth = for s in statements do statement unit (Set.union env (Set.ofList names)) selfHidden depth s
        let readIn = readBy unit selfHidden
        let read = readIn env
        match language, s with
        | FSharp, Reads r -> line depth $"useIt ({read r}, n)"
        | CSharp, Reads r -> line depth $"Use({read r}, n);"
        | VisualBasic, Reads r -> line depth $"Use({read r}, n)"
        | FSharp, Declares (name, statements) ->
            line depth "if n > 0 then"
            w.Note unit name false
            line (depth + 1) $"let {text name} = make ()"
            inner [ name ] statements (depth + 1)
            line (depth + 1) "()"
        | CSharp, Declares (name, statements) ->
            w.Note unit name false
            line depth $"{{ var {text name} = Make();"
            inner [ name ] statements (depth + 1)
            line depth "}"
        | VisualBasic, Declares (name, statements) ->
            w.Note unit name false
            line depth $"Using {text name} As Object = Make()"
            inner [ name ] statements (depth + 1)
            line depth "End Using"
        | FSharp, Loop (name, statements) ->
            w.Note unit name false
            line depth $"for {text name} in items do"
            inner [ name ] statements (depth + 1)
            line (depth + 1) "()"
        | CSharp, Loop (name, statements) ->
            w.Note unit name false
            line depth $"foreach (var {text name} in items) {{"
            inner [ name ] statements (depth + 1)
            line depth "}"
        | VisualBasic, Loop (name, statements) ->
            w.Note unit name false
            line depth $"For Each {text name} As Object In items"
            inner [ name ] statements (depth + 1)
            line depth "Next"
        | _, Lambda (name, r) ->
            w.Note unit name false
            let r = readIn (env.Add name) r
            match language with
            | FSharp -> line depth $"run (fun {text name} -> useIt ({r}, n))"
            | CSharp -> line depth $"Run({text name} => Use({r}, n));"
            | VisualBasic -> line depth $"Run(Function({text name}) Take({r}, n))"
        | FSharp, Rebinds statements ->
            line depth "if n > 1 then"
            line (depth + 1) "let self = other"
            for s in statements do statement unit env true (depth + 1) s
            line (depth + 1) "()"
        | _, Rebinds statements -> for s in statements do statement unit env selfHidden depth s
        | VisualBasic, Helper _ -> ()
        | _, Helper (name, statements) ->
            let helper = w.NewHelper ()
            line depth (if language = FSharp then $"let {helper} {text name} =" else $"void {helper}(object {text name}) {{")
            for s in statements do statement helper (env.Add name) selfHidden (depth + 1) s
            line (depth + 1) (if language = FSharp then "()" else "}")
        | _, InType name ->
            w.Note unit name false
            match language with
            | FSharp -> line depth $"useIt (unbox<{text name}> n, n)"
            | CSharp -> line depth $"Use(new List<{text name}>(), n);"
            | VisualBasic -> line depth $"Use(New List(Of {text name})(), n)"
        | _, InPath name ->
            w.Note unit name false
            match language with
            | FSharp -> line depth $"useIt (unbox<{text name}.Line> n, n)"
            | CSharp -> line depth $"Use(new {text name}.Line(), n);"
            | VisualBasic -> line depth $"Use(New {text name}.Line(), n)"
        | _, OfEach name ->
            w.Note unit name false
            match language with
            | FSharp -> line depth $"useIt (items |> List.map _.{text name}, n)"
            | CSharp -> line depth $"Use(other is {{ {text name}.Length: 3 }}, n);"
            | VisualBasic -> line depth $"Use(other.{text name}, n)"
        | _, Query (name, r) ->
            w.Note unit name false
            let r = readIn (env.Add name) r
            match language with
            | FSharp -> line depth $"useIt (query {{ for i in items do groupBy i into {text name}; select ({r}) }}, n)"
            | CSharp -> line depth $"Use(from i in items join j in items on i equals j into {text name} select {r}, n);"
            | VisualBasic -> line depth $"Use(From i In items Group By k = i Into {text name} = Group Select z = {r}, n)"
        | _, InLabel name ->
            w.Note unit name false
            match language with
            | FSharp -> line depth $"useIt ({{ {text name} = 1 }}, n)"
            | CSharp -> line depth $"Use(new Made {{ {text name} = 1 }}, n);"
            | VisualBasic -> line depth $"Use(New Made With {{.{text name} = 1}}, n)"
    let run depth =
        let env = Set.singleton body.Parameter
        let nameless = language = FSharp && body.Nameless
        for s in body.Statements do statement "Run" env nameless depth s
    match language with
    | CSharp ->
        line 0 "namespace N { partial class Store {"
        line 1 "object port, spare;"
        if body.Split then line 0 "} }\nnamespace N { partial class Store {"
        line 1 "object Output { get; set; } object Target => null;"
        line 1 $"void Run(object {text body.Parameter}, int n) {{"
        run 2
        line 1 "} } }"
    | VisualBasic ->
        line 0 "Namespace N\nPartial Class Store\nPrivate port, spare As Object"
        if body.Split then line 0 "End Class\nEnd Namespace\nNamespace n\nPartial Class STORE"
        line 0 "Property Output As Object\nProperty Target As Object"
        line 1 $"Sub Run({text body.Parameter} As Object, n As Integer)"
        run 2
        line 0 "End Sub\nEnd Class\nEnd Namespace"
    | FSharp ->
        line 0 "module M"
        line 0 (if body.Split then "type Store (port: obj, spare: obj) =" else "type Store (port: obj) =\n    let spare = port")
        line 1 "member val Output = port with get, set"
        line 1 "member _.Target = port"
        line 1 $"""member {if body.Nameless then "_" else "self"}.Run ({text body.Parameter}: obj, n: int) ="""
        run 2
        line 2 "()"
    w.Source, w.Units

/// What is wrong with how the names of body are read in language, if anything.
let problem language (body: Body) =
    let source, units = write language body
    let file = match language with CSharp -> "Store.cs" | VisualBasic -> "Store.vb" | FSharp -> "Store.fs"
    let bare (t: BodyToken) = t.Text.TrimStart('@').Trim '`'
    let same (s: string) = if language = VisualBasic then s.ToLowerInvariant () else s
    let known = Set.map same texts
    let found = (Core.analyzeSource file source).Functions
    units
    |> List.tryPick (fun (unit, expected, selves) ->
        let f = found |> List.find (fun f -> f.SimpleName = unit)
        let actual = [ for t in f.BodyTokens do if known.Contains (bare t) then bare t, t.Role = BodyRole.Field ]
        let expected = expected |> List.map (fun (name, field) -> same name, field)
        let found = f.BodyTokens |> Array.filter (fun t -> t.Role = BodyRole.SelfQualifier) |> Array.length
        if actual = expected && found = selves then None else Some $"{unit}\n{source}\nexpected {expected}, {selves} self qualifiers\nactual   {actual}, {found}")

type Bodies =
    static member Body () =
        let name = Gen.elements pool
        let some most one =
            gen {
                let! n = Gen.choose (1, most)
                return! Gen.listOfLength n one
            }
        let read = Gen.frequency [ 4, Gen.map Bare name; 3, Gen.map OfSelf name; 1, Gen.map OfOther name; 1, Gen.map Escaped name ]
        let rec statement depth =
            let leaves = [ 6, Gen.map Reads read; 2, Gen.map2 (fun n r -> Lambda (n, r)) name read; 1, Gen.map InType name; 1, Gen.map InPath name; 1, Gen.map InLabel name; 1, Gen.map OfEach name; 1, Gen.map2 (fun n r -> Query (n, r)) name read ]
            if depth = 0 then Gen.frequency leaves
            else
                let block = some 3 (statement (depth - 1))
                let named make = Gen.map2 (fun n b -> make (n, b)) name block
                Gen.frequency (leaves @ [ 2, named Declares; 1, named Loop; 2, named Helper; 1, Gen.map Rebinds block ])
        let bodies = Gen.map3 (fun p ss (split, nameless) -> { Parameter = p; Statements = ss; Split = split; Nameless = nameless }) name (some 5 (statement 3)) (Gen.two Arb.generate<bool>)
        let rec smaller s =
            match s with
            | Declares (_, b)
            | Loop (_, b)
            | Rebinds b
            | Helper (_, b) -> b :: (fewer b |> List.map (fun b -> [ (match s with Declares (n, _) -> Declares (n, b) | Loop (n, _) -> Loop (n, b) | Helper (n, _) -> Helper (n, b) | _ -> Rebinds b) ]))
            | _ -> []
        and fewer ss =
            [ for i in 0 .. ss.Length - 1 do
                  let before, after = List.take i ss, List.skip (i + 1) ss
                  before @ after
                  for inside in smaller ss[i] do before @ inside @ after ]
        Arb.fromGenShrink (bodies, fun b -> fewer b.Statements |> Seq.filter (List.isEmpty >> not) |> Seq.map (fun ss -> { b with Statements = ss }))

/// A few bodies of two fields each, in a few types: the shape is the same, so
/// only fields, and a qualifier, tell them apart.
type private Reader = { Type: int; First: int; Second: int; Qualified: bool }

let private readers =
    Gen.map3 (fun t (a, b) q -> { Type = t; First = a; Second = b; Qualified = q }) (Gen.choose (0, 2)) (Gen.two (Gen.choose (0, 2))) Arb.generate<bool>
    |> Gen.filter (fun r -> r.First <> r.Second)
    |> Gen.listOf
    |> Arb.fromGen

let private bodyOf line r : RepeatedBodies.Body =
    let token role text = { Line = line; Text = text; Window = WindowKind.Content; Role = role }
    { Place = { Path = "A.cs"; Name = $"{line}"; Span = fixtureSpan { FromLine = line; ToLine = line } 2 }
      Container = string r.Type
      Language = SourceLanguage.CSharp
      DeclaredIn = Map.empty
      SelfQualifiers = set [ "this" ]
      Spellings = Map.empty
      Tokens =
        [| if r.Qualified then
               token BodyRole.SelfQualifier "this"
               token BodyRole.Other "."
           token BodyRole.Field $"f{r.First}"
           token BodyRole.Other "-"
           token BodyRole.Field $"f{r.Second}" |] }

/// Could these be one group: no type uses a field in both places?
let private agree a b = a.Type <> b.Type || (a.First <> b.Second && a.Second <> b.First)

let private config =
    let cases, seed =
        match Environment.GetEnvironmentVariable "GENERATED_CASES" with
        | null
        | "" -> 500, Some (Random.StdGen (20261224, 1))
        | n -> int n, None
    { Config.QuickThrowOnFailure with MaxTest = cases; Arbitrary = [ typeof<Bodies> ]; Replay = seed }

[<Tests>]
let tests =
    testList "fields, generated" [
        for language in [ CSharp; VisualBasic; FSharp ] do
            testPropertyWithConfig config $"{language} names are fields where nothing nearer declares them" (fun body ->
                problem language body |> Option.iter (failtestf "%s"))
        testPropertyWithConfig config "no two bodies that could be a group are both left out, and no group swaps fields" (Prop.forAll readers (fun rs ->
            let groups = (RepeatedBodies.find 1 (rs |> List.mapi (fun i r -> bodyOf (i + 1) r))).Groups
            let at (p: Place) = rs[p.Line - 1]
            let byField = groups |> List.filter (fun g -> g.Match <> Exact) |> List.map (fun g -> g.Definitions |> List.map (fun p -> p.Line))
            Check.equal (List.concat byField |> List.distinct |> List.length) (byField |> List.sumBy List.length) "a body in two groups"
            for g in groups do
                Check.isEmpty (List.allPairs g.Definitions g.Definitions |> List.filter (fun (a, b) -> not (agree (at a) (at b)))) "swapped in a group"
            let grouped = List.concat byField |> Set.ofList
            let left = rs |> List.indexed |> List.filter (fun (i, _) -> not (grouped.Contains (i + 1))) |> List.map snd
            let missed = List.allPairs left left |> List.filter (fun (a, b) -> agree a b && { a with Type = 0 } <> { b with Type = 0 })
            Check.isEmpty missed "left out though they agree"))
    ]

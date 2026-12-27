/// What the C# and VB adapters share in reading Roslyn's syntax tree, which
/// both languages' nodes derive from: where a node is, and what lies under it.
module DotnetMetrics.Roslyn

open System.Collections.Generic
open Microsoft.CodeAnalysis

let private lineSpan (n: SyntaxNode) = n.SyntaxTree.GetLineSpan n.Span
let startLine (n: SyntaxNode) = (lineSpan n).StartLinePosition.Line + 1
let endLine (n: SyntaxNode) = (lineSpan n).EndLinePosition.Line + 1
let startColumn (n: SyntaxNode) = (lineSpan n).StartLinePosition.Character + 1
/// Just past the node's last character.
let endColumn (n: SyntaxNode) = (lineSpan n).EndLinePosition.Character + 1

/// The nodes under n, not descending into (nor yielding) those stop picks.
let within (stop: SyntaxNode -> bool) (n: SyntaxNode) : SyntaxNode seq =
    n.DescendantNodes (fun d -> d = n || not (stop d)) |> Seq.filter (stop >> not)

/// The lines a span of tree covers.
let spanLines (tree: SyntaxTree) (span: Text.TextSpan) =
    let s = tree.GetLineSpan span
    [ s.StartLinePosition.Line + 1 .. s.EndLinePosition.Line + 1 ]

/// A lint finding where n starts.
let findingAt path ruleId (n: SyntaxNode) = Lint.finding path (startLine n) (startColumn n) ruleId

/// Where the names under n that says name something other than a value start.
let labels<'t when 't :> SyntaxNode> (says: 't -> bool) (n: SyntaxNode) =
    n.DescendantNodes ()
    |> Seq.choose (function
        | :? 't as name when says name ->
            let p = name.GetLocation().GetLineSpan().StartLinePosition
            Some (p.Line + 1, p.Character + 1)
        | _ -> None)
    |> Set.ofSeq

/// The names name gives n and the nodes around it, outermost first.
let pathOf (name: SyntaxNode -> string option) (n: SyntaxNode) =
    n.AncestorsAndSelf () |> Seq.choose name |> Seq.rev |> String.concat "."

/// What the names under n that say something other than a value say, as
/// says marks each node's.
let nameUses (says: (SyntaxToken -> Syntax.NameUse -> unit) -> SyntaxNode -> unit) (n: SyntaxNode) =
    let uses = Syntax.NameUses ()
    let mark (t: SyntaxToken) said =
        let p = t.GetLocation().GetLineSpan().StartLinePosition
        Syntax.addUse uses (p.Line + 1) (p.Character + 1) said
    for d in n.DescendantNodes () do says mark d
    uses

/// The type around a node, as owner names it, and the fields any of its
/// declarations among nodes has: a partial type can have several, and a
/// nested type has its own.
let fieldsByType<'t when 't :> SyntaxNode> (isType: 't -> bool) (owner: 't -> string) (fields: 't -> string seq) (nodes: SyntaxNode seq) =
    let declared = Dictionary<string, HashSet<string>> ()
    for n in nodes do
        match n with
        | :? 't as t when isType t ->
            let key = owner t
            if not (declared.ContainsKey key) then declared[key] <- HashSet<string> ()
            declared[key].UnionWith (fields t)
        | _ -> ()
    fun (n: SyntaxNode) ->
        n.Ancestors ()
        |> Seq.tryPick (function
            | :? 't as t when isType t ->
                let key = owner t
                Some (key, declared[key])
            | _ -> None)
        |> Option.defaultWith (fun () -> "", HashSet<string> ())

/// How an identifier can read a field.
type Reach =
    /// Through this, Me or MyClass, at the node given.
    | Through of SyntaxNode
    | Bare
    | Elsewhere

/// Does a local, parameter, range variable or local function hide the field
/// or property name at position? isField tells a primary constructor's
/// parameter, which is a field, from others. Scopes are syntax: the file
/// needs no references for this.
let hidden (model: SemanticModel) (isField: IParameterSymbol -> bool) name position =
    model.LookupSymbols (position, name = name)
    |> Seq.exists (function
        | :? ILocalSymbol
        | :? IRangeVariableSymbol -> true
        | :? IParameterSymbol as p -> not (isField p)
        | :? IMethodSymbol as m -> m.MethodKind = MethodKind.LocalFunction
        | _ -> false)

/// Whether a node under n declares a name.
let declaresWithin (names: SyntaxNode -> string seq) (n: SyntaxNode) =
    let declarations =
        n.DescendantNodesAndSelf ()
        |> Seq.collect (fun d -> names d |> Seq.map (fun name -> name, d.SpanStart))
        |> Seq.groupBy fst
        |> Seq.map (fun (name, places) -> name, places |> Seq.map snd |> Seq.sort |> Array.ofSeq)
        |> readOnlyDict
    fun name (scope: SyntaxNode) ->
        match declarations.TryGetValue name with
        | true, places ->
            let at = System.Array.BinarySearch (places, scope.SpanStart)
            let first = if at < 0 then ~~~at else at
            first < places.Length && places[first] < scope.Span.End
        | _ -> false

/// ask's answers, each worked out once.
let remembered (ask: string -> int -> bool) =
    let answers = Dictionary<struct (string * int), bool> ()
    fun name position ->
        match answers.TryGetValue (struct (name, position)) with
        | true, answer -> answer
        | _ ->
            let answer = ask name position
            answers[struct (name, position)] <- answer
            answer

/// Where ids name fields, each with how it reaches them, and where one reads
/// like a local, as one of that name is declared elsewhere in the body, but
/// is none. isHidden tells whether a local hides the name there.
let fieldRoles (isHidden: string -> SyntaxNode -> bool) (isDeclared: string -> bool) (fields: HashSet<string>) (ids: (string * SyntaxNode * Reach) seq) : Syntax.FieldRoles =
    let roles = Syntax.FieldRoles ()
    let mark (n: SyntaxNode) role =
        let p = (lineSpan n).StartLinePosition
        roles[struct (p.Line + 1, p.Character + 1)] <- role
    for name, id, reach in ids do
        let isField = fields.Contains name
        match reach with
        | Through self when isField ->
            mark self BodyRole.SelfQualifier
            mark id BodyRole.Field
        | Bare when isField -> if not (isHidden name id) then mark id BodyRole.Field
        | Bare when isDeclared name && not (isHidden name id) -> mark id BodyRole.Other
        | _ -> ()
    roles

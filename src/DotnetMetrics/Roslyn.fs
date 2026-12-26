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

/// Is a name that only lambdas and local functions in root declare outside
/// them all at position? Syntax alone, as the model takes time in proportion
/// to the depth of the code for each name. declares gives the name of a token
/// that may be more than a read of it: a scope taken for wider than it is
/// tells less, and never takes a local for something else.
let outsideFunctions (isFunction: SyntaxNode -> bool) (declares: SyntaxToken -> string option) (root: SyntaxNode) =
    let functionOf (t: SyntaxToken) =
        t.Parent.Ancestors () |> Seq.takeWhile (fun a -> not (obj.ReferenceEquals (a, root))) |> Seq.tryFind isFunction
    // outermost first, so a function inside the last one kept adds nothing
    let outermost (spans: Text.TextSpan seq) =
        let kept = List<Text.TextSpan> ()
        for s in spans |> Seq.sortBy (fun s -> s.Start, -s.Length) do
            if kept.Count = 0 || s.Start >= kept[kept.Count - 1].End then kept.Add s
        kept
    let scopes = Dictionary<string, List<Text.TextSpan>> ()
    for name, tokens in root.DescendantTokens () |> Seq.choose (fun t -> declares t |> Option.map (fun name -> name, t)) |> Seq.groupBy fst do
        let functions = tokens |> Seq.map (snd >> functionOf) |> Seq.toArray
        if functions |> Array.forall Option.isSome then scopes[name] <- functions |> Seq.map (fun f -> f.Value.Span) |> outermost
    fun name (position: int) ->
        match scopes.TryGetValue name with
        | true, spans ->
            let mutable low, high = 0, spans.Count
            while low < high do
                let mid = (low + high) / 2
                if spans[mid].Start <= position then low <- mid + 1 else high <- mid
            low = 0 || position >= spans[low - 1].End
        | _ -> false

/// Where ids name fields, each with how it reaches them, and where one stands
/// outside every scope that declares its name.
let fieldRoles (isHidden: string -> SyntaxNode -> bool) (isOutside: string -> int -> bool) (fields: HashSet<string>) (ids: (string * SyntaxNode * Reach) seq) : Syntax.FieldRoles =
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
        | Bare when isOutside name id.SpanStart -> mark id BodyRole.Other
        | _ -> ()
    roles

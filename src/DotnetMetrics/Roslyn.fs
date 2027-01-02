/// What the C# and VB adapters share in reading Roslyn's syntax tree, which
/// both languages' nodes derive from: where a node is, and what lies under it.
module DotnetMetrics.Roslyn

open System.Collections.Generic
open Microsoft.CodeAnalysis

let private lineSpan (n: SyntaxNode) = n.SyntaxTree.GetLineSpan n.Span
let position (p: Text.LinePosition) =
    { SourcePosition.Line = p.Line + 1; SourcePosition.Column = p.Character + 1 }

let tokenPosition (t: SyntaxToken) = position (t.SyntaxTree.GetLineSpan t.Span).StartLinePosition

let sourceSpan (n: SyntaxNode) =
    let span = lineSpan n
    { SourceSpan.Start = position span.StartLinePosition; SourceSpan.End = position span.EndLinePosition }

let offsetSpan (span: Text.TextSpan) =
    ValueSome { OffsetSpan.Offset = span.Start; OffsetSpan.Length = span.Length }

let startPosition (n: SyntaxNode) = position (lineSpan n).StartLinePosition
let startLine (n: SyntaxNode) = (startPosition n).Line
let endLine (n: SyntaxNode) = (sourceSpan n).End.Line
let startColumn (n: SyntaxNode) = (startPosition n).Column
/// Just past the node's last character.
let endColumn (n: SyntaxNode) = (sourceSpan n).End.Column

/// Include every pair of parentheses around n when matching its use in the parent.
let rec includingParentheses<'p when 'p :> SyntaxNode> (n: SyntaxNode) : SyntaxNode =
    LargeStack.guard ()
    match n.Parent with
    | :? 'p as p -> includingParentheses<'p> p
    | _ -> n

/// The nodes under n, not descending into (nor yielding) those stop picks.
let within (stop: SyntaxNode -> bool) (n: SyntaxNode) : SyntaxNode seq =
    n.DescendantNodes (fun d -> d = n || not (stop d)) |> Seq.filter (stop >> not)

/// The lines a span of tree covers.
let spanLines (tree: SyntaxTree) (span: Text.TextSpan) =
    let s = tree.GetLineSpan span
    [ s.StartLinePosition.Line + 1 .. s.EndLinePosition.Line + 1 ]

let literalValue (token: SyntaxToken) =
    match token.Value with
    | :? string as s -> Some (LiteralValue.Text s)
    | :? int as n -> Some (LiteralValue.Integer n)
    | :? char as c -> Some (LiteralValue.Character c)
    | _ -> None

type LiteralSign = UnaryPlus | UnaryMinus

let signedInteger sign (token: SyntaxToken) =
    match token.Value with
    | :? int as n ->
        match sign with
        | UnaryPlus -> Some (LiteralValue.Integer n)
        | UnaryMinus when n <> System.Int32.MinValue -> Some (LiteralValue.Integer -n)
        | UnaryMinus -> None
    | _ -> None

/// A lint finding where n starts.
let findingAt path ruleId (n: SyntaxNode) = Lint.finding path (startPosition n) ruleId

/// Where the names under n that says name something other than a value start.
let labels<'t when 't :> SyntaxNode> (says: 't -> bool) (n: SyntaxNode) =
    n.DescendantNodes ()
    |> Seq.choose (function
        | :? 't as name when says name ->
            Some (startPosition name)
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
        Syntax.addUse uses (tokenPosition t) said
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
            (getOrAdd declared (owner t) HashSet).UnionWith (fields t)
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

/// How a language's syntax declares locals.
type Locals =
    { /// The names a node declares.
      Names: SyntaxNode -> string seq
      /// The member, function or lambda that sees what a node declares all
      /// through: a parameter's, or a local's of its outermost block. None
      /// where the scope is another.
      Owner: SyntaxNode -> SyntaxNode option
      /// Is it a lambda or a query?
      IsNested: SyntaxNode -> bool
      /// Is it one that may declare names that Names doesn't read?
      DeclaresMore: SyntaxNode -> bool
      /// The statement or the like that a node starts, if it does, and where
      /// the model reads that line's names.
      LineStart: SyntaxNode -> int option }

/// How deep lambdas and queries may nest in code the model is asked about: it
/// binds all of the outermost one, in time that doubles with each inside another.
let private deepest = 12

let private nestsTooDeep isNested (n: SyntaxNode) =
    let depth (d: SyntaxNode) = d.Ancestors () |> Seq.takeWhile (fun a -> not (obj.ReferenceEquals (a, n))) |> Seq.filter isNested |> Seq.truncate deepest |> Seq.length
    n.DescendantNodes () |> Seq.filter isNested |> Seq.exists (fun d -> depth d >= deepest)

/// Whether the name that the node id under member reads is a local there.
/// Syntax tells for names declared only as parameters or in outermost blocks;
/// ask, the model, for any other, and for one that maybeLocal tells it may
/// know though syntax shows no declaration. It is asked before the lambdas,
/// queries and statement around the name that don't declare it, as each answer
/// takes time in proportion to the depth of the code. In lambdas nested too
/// deep to ask, a name counts as no local: it is compared as written, which
/// can part copies but never takes two methods for one.
let isLocalIn (locals: Locals) (ask: string -> int -> bool) (maybeLocal: string -> SyntaxNode -> bool) (memberNode: SyntaxNode) =
    let declarations =
        lazy (
            memberNode.DescendantNodesAndSelf ()
            |> Seq.collect (fun d -> locals.Names d |> Seq.map (fun name -> name, d))
            |> Seq.groupBy fst
            |> Seq.map (fun (name, found) ->
                let nodes = found |> Seq.map snd |> Array.ofSeq
                let owners = HashSet<SyntaxNode> (nodes |> Seq.choose locals.Owner, HashIdentity.Reference)
                name, struct (nodes |> Array.map _.SpanStart |> Array.sort, owners, nodes |> Array.forall (locals.Owner >> Option.isSome)))
            |> readOnlyDict)
    let isTooDeep = lazy (nestsTooDeep locals.IsNested memberNode)
    let askOnce: string -> int -> bool = FSharpPlus.Memoization.memoizeN ask
    let askAbout name (places: int array) (id: SyntaxNode) =
        let declares (scope: SyntaxNode) =
            let at = System.Array.BinarySearch (places, scope.SpanStart)
            let first = if at < 0 then ~~~at else at
            first < places.Length && places[first] < scope.Span.End
        let nested = id.Ancestors () |> Seq.takeWhile (fun a -> not (obj.ReferenceEquals (a, memberNode))) |> Seq.filter locals.IsNested |> List.ofSeq
        let passed = nested |> List.takeWhile (fun scope -> not (declares scope || locals.DeclaresMore scope))
        let isPast (line: SyntaxNode) = nested |> List.skip passed.Length |> List.tryHead |> Option.exists (fun scope -> line.Span.Contains scope.Span)
        let start = passed |> List.tryLast |> Option.defaultValue id
        if passed.Length < nested.Length && isTooDeep.Value then false
        else
            start.Ancestors ()
            |> Seq.tryPick (fun a -> locals.LineStart a |> Option.map (fun position -> if declares a || isPast a then start.SpanStart else position))
            |> Option.defaultValue start.SpanStart
            |> askOnce name
    fun name (id: SyntaxNode) ->
        match declarations.Value.TryGetValue name with
        | true, struct (places, owners, isKnown) ->
            owners.Contains memberNode
            || owners.Count > 0 && id.Ancestors () |> Seq.exists owners.Contains
            || (not isKnown || maybeLocal name id) && askAbout name places id
        | _ -> maybeLocal name id && askAbout name [||] id

/// Where ids name fields, each with how it reaches them, and where one reads
/// like a local, as one of that name is declared elsewhere in the body, but
/// is none. isHidden tells whether a local hides the name there, and isField
/// whether it names a field.
let fieldRoles (isHidden: string -> SyntaxNode -> bool) (isDeclared: string -> bool) (isField: string -> SyntaxNode -> Reach -> bool) (ids: (string * SyntaxNode * Reach) seq) : Syntax.FieldRoles =
    let roles = Syntax.FieldRoles ()
    let mark (n: SyntaxNode) role =
        roles[startPosition n] <- role
    for name, id, reach in ids do
        match reach with
        | Through self when isField name id reach ->
            mark self BodyRole.SelfQualifier
            mark id BodyRole.Field
        | Bare when isField name id reach -> mark id BodyRole.Field
        | Bare when isDeclared name && not (isHidden name id) -> mark id BodyRole.Other
        | _ -> ()
    roles

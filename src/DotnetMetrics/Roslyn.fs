/// What the C# and VB adapters share in reading Roslyn's syntax tree, which
/// both languages' nodes derive from: where a node is, and what lies under it.
module DotnetMetrics.Roslyn

open System.Collections.Generic
open Microsoft.CodeAnalysis

let private lineSpan (n: SyntaxNode) = n.SyntaxTree.GetLineSpan n.Span
let private position (p: Text.LinePosition) =
    { SourcePosition.Line = p.Line + 1; SourcePosition.Column = p.Character + 1 }

let sourceSpan (n: SyntaxNode) =
    let span = lineSpan n
    { SourceSpan.Start = position span.StartLinePosition; SourceSpan.End = position span.EndLinePosition }

let offsetSpan (span: Text.TextSpan) =
    ValueSome { OffsetSpan.Offset = span.Start; OffsetSpan.Length = span.Length }

let startLine (n: SyntaxNode) = (sourceSpan n).Start.Line
let endLine (n: SyntaxNode) = (sourceSpan n).End.Line
let startColumn (n: SyntaxNode) = (sourceSpan n).Start.Column
/// Just past the node's last character.
let endColumn (n: SyntaxNode) = (sourceSpan n).End.Column

/// The nodes under n, not descending into (nor yielding) those stop picks.
let within (stop: SyntaxNode -> bool) (n: SyntaxNode) : SyntaxNode seq =
    n.DescendantNodes (fun d -> d = n || not (stop d)) |> Seq.filter (stop >> not)

/// The lines a span of tree covers.
let spanLines (tree: SyntaxTree) (span: Text.TextSpan) =
    let s = tree.GetLineSpan span
    [ s.StartLinePosition.Line + 1 .. s.EndLinePosition.Line + 1 ]

/// A lint finding where n starts.
let findingAt path ruleId (n: SyntaxNode) = Lint.finding path (sourceSpan n).Start ruleId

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
        let p = (lineSpan n).StartLinePosition
        roles[struct (p.Line + 1, p.Character + 1)] <- role
    for name, id, reach in ids do
        match reach with
        | Through self when isField name id reach ->
            mark self BodyRole.SelfQualifier
            mark id BodyRole.Field
        | Bare when isField name id reach -> mark id BodyRole.Field
        | Bare when isDeclared name && not (isHidden name id) -> mark id BodyRole.Other
        | _ -> ()
    roles

/// A type and those it derives from, nearest first.
let basesOf (t: INamedTypeSymbol) = t |> Seq.unfold (fun b -> if isNull b then None else Some (b, b.BaseType))

let derivesFrom (t: INamedTypeSymbol) (around: INamedTypeSymbol) =
    basesOf around
    |> Seq.exists (fun b -> SymbolEqualityComparer.Default.Equals (b.OriginalDefinition, t.OriginalDefinition))

/// What a name that is no local stands for, as far as its file tells.
type Named =
    /// A field, property, event or primary constructor's parameter of the type
    /// around the name.
    | Data
    /// The type around the name, one around that, or one either derives from.
    | OwnType
    /// Another type, or a member of one that a using static brings in.
    | OtherType of fullName: string
    | Namespace of INamespaceSymbol
    /// A method, or a name the file may not tell the meaning of, which may be one.
    | MaybeMethod

/// A name that follows another in a path, and the path up to it.
type Step = { Name: string; Arity: int; Path: SyntaxNode }

/// How a language's syntax has paths of names, as Ns.Cfg.Count.
type Paths =
    { /// The type declaration around a node.
      TypeAround: SyntaxNode -> SyntaxNode option
      /// Where in a type declaration its members are in scope, and no member's locals.
      Inside: SyntaxNode -> int option
      /// Does a name stand for the root namespace?
      IsRoot: SyntaxNode -> bool
      /// What follows a name, or a path, as its receiver.
      Next: SyntaxNode -> Step option }

/// Is t the type around code, one around that, or one either derives from?
let rec isOwn (t: INamedTypeSymbol) (around: INamedTypeSymbol) =
    not (isNull around) && (derivesFrom t around || isOwn t around.ContainingType)

/// The innermost type a path leads to from a namespace or a type, n, as
/// Ns.Cfg.Inner.Count does from Ns or Cfg to Ns.Cfg.Inner. sees tells whether
/// the code there may use a symbol.
let rec private typeUnder (paths: Paths) (sees: ISymbol -> bool) (from: INamespaceOrTypeSymbol) (n: SyntaxNode) : INamedTypeSymbol option =
    LargeStack.guard ()
    let inner =
        paths.Next n
        |> Option.bind (fun next ->
            let holders =
                match from with
                | :? INamedTypeSymbol as t -> Seq.append (basesOf t) t.AllInterfaces |> Seq.cast<INamespaceOrTypeSymbol>
                // a VB namespace has the members of its modules too
                | _ -> Seq.append [ from ] (from.GetTypeMembers () |> Seq.filter (fun t -> t.TypeKind = TypeKind.Module) |> Seq.cast)
            holders
            |> Seq.collect _.GetMembers(next.Name)
            // the nearest hides the others, a property or field of the name too,
            // but not one out of the code's reach
            |> Seq.filter sees
            |> Seq.tryFind (function :? INamedTypeSymbol as t -> t.Arity = next.Arity | :? IMethodSymbol when from.IsNamespace -> true | _ -> next.Arity = 0)
            |> Option.bind (function
                | :? INamespaceOrTypeSymbol as s -> typeUnder paths sees s next.Path
                | s when from.IsNamespace -> Some s.ContainingType
                | _ -> None))
    inner |> Option.orElse (match from with :? INamedTypeSymbol as t -> Some t | _ -> None)

/// What names stand for in a file, by the type around them, each asked of the model once.
let namedIn (paths: Paths) (model: Lazy<SemanticModel>) =
    // each with the namespace or type it names, if one, which a path may lead on from
    let answers = Dictionary<struct (int * string * int), struct (Named * INamespaceOrTypeSymbol option)> ()
    // a generic type's members are one place whatever its arguments
    let other (t: INamedTypeSymbol) = OtherType (t.OriginalDefinition.ToDisplayString ())
    let symbolOf (around: SyntaxNode option) =
        match around with
        | Some t -> ModelExtensions.GetDeclaredSymbol (model.Value, t) :?> INamedTypeSymbol
        | None -> null
    let typed around (t: INamedTypeSymbol) = if isOwn t (symbolOf around) then OwnType else other t
    let ask around position name arity =
        let found = model.Value.LookupSymbols (position, name = name) |> List.ofSeq
        // an alias is written without its type's arguments
        let named: ISymbol -> INamespaceOrTypeSymbol option =
            function
            | :? IAliasSymbol as a when arity = 0 -> Some a.Target
            | :? INamedTypeSymbol as t when t.Arity <> arity -> None
            | :? INamespaceOrTypeSymbol as s -> Some s
            | _ -> None
        let isData (s: ISymbol) = s.Kind = SymbolKind.Field || s.Kind = SymbolKind.Property || s.Kind = SymbolKind.Event || s.Kind = SymbolKind.Parameter
        match found with
        | _ when found |> List.exists (fun s -> s.Kind = SymbolKind.Method) -> struct (MaybeMethod, None)
        | s :: _ when isData s && not (isNull s.ContainingType) ->
            let own = symbolOf around
            let meaning =
                if not (isNull own) && derivesFrom s.ContainingType own then Data
                // a base the file doesn't declare may have a method that hides an outer type's field
                elif isOwn s.ContainingType own then MaybeMethod
                else other s.ContainingType
            struct (meaning, None)
        | _ ->
            found
            |> List.tryPick named
            |> Option.bind (function
                | :? INamedTypeSymbol as t -> Some (struct (typed around t, Some (t :> INamespaceOrTypeSymbol)))
                | :? INamespaceSymbol as n -> Some (struct (Namespace n, Some (n :> INamespaceOrTypeSymbol)))
                | _ -> None)
            |> Option.defaultValue (struct (MaybeMethod, None))
    fun (n: SyntaxNode) name arity ->
        let around = paths.TypeAround n
        let position = around |> Option.bind paths.Inside |> Option.defaultValue n.SpanStart
        let key = struct (position, name, arity)
        let struct (answer, found) =
            match answers.TryGetValue key with
            | true, answer -> answer
            | _ ->
                let answer = ask around position name arity
                answers[key] <- answer
                answer
        let from =
            if paths.IsRoot n then Some (model.Value.Compilation.GlobalNamespace :> INamespaceOrTypeSymbol) else found
        let sees (s: ISymbol) =
            match symbolOf around with
            | null -> s.DeclaredAccessibility <> Accessibility.Private
            | own -> model.Value.Compilation.IsSymbolAccessibleWithin (s, own)
        match from |> Option.bind (fun from -> typeUnder paths sees from n) with
        | Some t when not (obj.ReferenceEquals (t, from.Value)) -> typed around t
        | _ -> answer

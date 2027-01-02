/// The C# adapter: Roslyn's syntax tree read into the model the metrics share.
///
/// The decision table (cyclomatic complexity), one each:
///   if, ?:, while, do, for, foreach, catch, a case label, a switch expression
///   arm other than a bare discard, &&, ||, ??, ??=, ?., and/or patterns
///
/// Cognitive complexity: if, ?:, switch, loops and catch add 1 plus nesting
/// depth; else-if adds a flat 1; a run of like logical operators adds a flat 1;
/// goto adds a flat 1; lambdas and anonymous methods add nothing but nest what
/// they hold. Local functions are named helpers, measured as units of their own.
module DotnetMetrics.CSharp

open System
open System.Collections.Generic
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax
open DotnetMetrics.Syntax
open DotnetMetrics.Roslyn

let private parseOptions = CSharpParseOptions (LanguageVersion.Preview, DocumentationMode.Parse)

// --- tokens ---------------------------------------------------------------

let private closing =
    set [ SyntaxKind.CloseParenToken
          SyntaxKind.CloseBraceToken
          SyntaxKind.CloseBracketToken
          SyntaxKind.SemicolonToken
          SyntaxKind.CommaToken ]

let private stringKinds =
    set [ SyntaxKind.StringLiteralToken
          SyntaxKind.Utf8StringLiteralToken
          SyntaxKind.SingleLineRawStringLiteralToken
          SyntaxKind.Utf8SingleLineRawStringLiteralToken
          SyntaxKind.MultiLineRawStringLiteralToken
          SyntaxKind.Utf8MultiLineRawStringLiteralToken
          SyntaxKind.InterpolatedStringStartToken
          SyntaxKind.InterpolatedVerbatimStringStartToken
          SyntaxKind.InterpolatedSingleLineRawStringStartToken
          SyntaxKind.InterpolatedMultiLineRawStringStartToken
          SyntaxKind.InterpolatedStringTextToken
          SyntaxKind.InterpolatedStringEndToken
          SyntaxKind.InterpolatedRawStringEndToken ]

/// Keywords that compute rather than direct; openers, case and switch-arm
/// separators, and names that work as keywords, which don't.
let private structure =
    structural (set [ "is"; "as"; "typeof"; "sizeof"; "new"; "await" ]) (set [ "("; "{"; "["; ":"; "=>"; "var"; "_"; "nameof" ])

let private tokenKind (t: SyntaxToken) =
    let k = t.Kind ()
    if k = SyntaxKind.IdentifierToken then Identifier
    elif k = SyntaxKind.NumericLiteralToken || k = SyntaxKind.CharacterLiteralToken then Literal
    elif stringKinds.Contains k then StringLiteral
    elif k = SyntaxKind.TrueKeyword || k = SyntaxKind.FalseKeyword || k = SyntaxKind.NullKeyword then Literal
    elif SyntaxFacts.IsKeywordKind k then Keyword
    elif closing.Contains k then Closing
    else Operator

let private token (t: SyntaxToken) =
    let at = tokenPosition t
    { Kind = tokenKind t
      Text = t.Text
      Line = at.Line
      Column = at.Column }

let private tokensOf (spans: Text.TextSpan list) (n: SyntaxNode) =
    n.DescendantTokens ()
    |> Seq.filter (fun t -> not (t.IsKind SyntaxKind.EndOfFileToken) && not (t.IsMissing))
    |> Seq.filter (fun t -> spans |> List.forall (fun s -> not (s.Contains t.Span)))
    |> Seq.map token
    |> List.ofSeq

let private declaredName (n: SyntaxNode) =
    match n with
    | :? ParameterSyntax as p -> Some p.Identifier.Text
    | :? VariableDeclaratorSyntax as v -> Some v.Identifier.Text
    | :? SingleVariableDesignationSyntax as d -> Some d.Identifier.Text
    | :? ForEachStatementSyntax as f -> Some f.Identifier.Text
    | :? CatchDeclarationSyntax as c -> Some c.Identifier.Text
    | :? LocalFunctionStatementSyntax as l -> Some l.Identifier.Text
    | :? FromClauseSyntax as q -> Some q.Identifier.Text
    | :? LetClauseSyntax as q -> Some q.Identifier.Text
    | :? JoinClauseSyntax as q -> Some q.Identifier.Text
    | :? JoinIntoClauseSyntax as q -> Some q.Identifier.Text
    | :? QueryContinuationSyntax as q -> Some q.Identifier.Text
    | _ -> None

/// The name a node declares, without an @.
let private namesIn (n: SyntaxNode) : string seq = declaredName n |> Option.map _.TrimStart('@') |> Option.toList |> Seq.ofList

let private locals (n: SyntaxNode) =
    n.DescendantNodesAndSelf () |> Seq.choose declaredName |> Seq.filter ((<>) "") |> Set.ofSeq

/// What reads the member id names: id itself, or the x.id it ends.
let private readOf (id: IdentifierNameSyntax) : SyntaxNode =
    match id.Parent with
    | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Name, id) -> m
    | _ -> id

/// Does id, a field's name, name a member of an anonymous object too, as in
/// new { Price } and new { this.Price }?
let private namesMember (id: IdentifierNameSyntax) =
    match (readOf id).Parent with
    | :? AnonymousObjectMemberDeclaratorSyntax as d -> isNull d.NameEquals
    | _ -> false

/// Does id start a type's or namespace's path, as Order in Order.Line, also
/// where a pattern or a case label holds a constant, or the path a property
/// pattern reads of another object, as in { Order.Line: 1 }?
let private startsPath (id: IdentifierNameSyntax) =
    let rec root (n: SyntaxNode) =
        match n.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Expression, n) -> root m
        | :? ExpressionColonSyntax -> true
        | _ -> false
    let rec isConstant (n: SyntaxNode) =
        match n.Parent with
        | :? ExpressionSyntax as e -> isConstant e
        | :? ConstantPatternSyntax
        | :? RelationalPatternSyntax
        | :? CaseSwitchLabelSyntax -> true
        | _ -> false
    let startsAccess =
        match id.Parent with
        | :? MemberAccessExpressionSyntax as m -> obj.ReferenceEquals (m.Expression, id)
        | _ -> false
    id.Parent :? QualifiedNameSyntax || root id || startsAccess && isConstant id

/// An identifier naming a parameter, a member of a new object or a type.
let private namesOther (id: IdentifierNameSyntax) =
    match id.Parent with
    | :? NameColonSyntax
    | :? NameEqualsSyntax -> true
    | :? AssignmentExpressionSyntax as a -> obj.ReferenceEquals (a.Left, id) && a.Parent :? InitializerExpressionSyntax
    | _ -> SyntaxFacts.IsInTypeOnlyContext id

/// An extension block stands in the type that holds its members.
let private isType (t: TypeDeclarationSyntax) = not (t :? ExtensionBlockDeclarationSyntax)

let private ownerOf (t: TypeDeclarationSyntax) =
    let names (n: NameSyntax) = n.DescendantTokens () |> Seq.map _.ValueText |> String.concat ""
    t
    |> pathOf (function
        | :? BaseNamespaceDeclarationSyntax as n -> Some (names n.Name)
        | :? TypeDeclarationSyntax as t when isType t -> Some $"{t.Identifier.ValueText}`{t.Arity}"
        | _ -> None)

let private fields (t: TypeDeclarationSyntax) =
    seq {
        if not (isNull t.ParameterList) then
            for p in t.ParameterList.Parameters do yield p.Identifier.ValueText
        for memberNode in t.Members do
            match memberNode with
            | :? FieldDeclarationSyntax as f ->
                for v in f.Declaration.Variables do yield v.Identifier.ValueText
            | :? PropertyDeclarationSyntax as p -> yield p.Identifier.ValueText
            | _ -> ()
    }

let private reach (id: IdentifierNameSyntax) =
    if namesOther id || namesMember id || startsPath id then Elsewhere
    else
        match id.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Name, id) ->
            if m.IsKind SyntaxKind.SimpleMemberAccessExpression && m.Expression :? ThisExpressionSyntax then Through m.Expression else Elsewhere
        | :? MemberBindingExpressionSyntax -> Elsewhere
        | _ -> Bare

let private isPrimary (p: IParameterSymbol) =
    p.DeclaringSyntaxReferences |> Seq.exists (fun r -> match r.GetSyntax().Parent.Parent with :? TypeDeclarationSyntax as t -> isType t | _ -> false)

let private localsOf: Locals =
    let ownerOfBlock (block: SyntaxNode) =
        match block.Parent with
        | :? BaseMethodDeclarationSyntax
        | :? AccessorDeclarationSyntax
        | :? LocalFunctionStatementSyntax
        | :? AnonymousFunctionExpressionSyntax as owner when (block :? BlockSyntax) -> Some owner
        | _ -> None
    { Names = namesIn
      Owner =
        function
        | :? ParameterSyntax as p -> Some (if p.Parent :? BaseParameterListSyntax then p.Parent.Parent else p.Parent)
        | :? VariableDeclaratorSyntax as v when (v.Parent.Parent :? LocalDeclarationStatementSyntax) -> ownerOfBlock v.Parent.Parent.Parent
        | :? LocalFunctionStatementSyntax as f -> ownerOfBlock f.Parent
        | _ -> None
      IsNested = fun n -> n :? AnonymousFunctionExpressionSyntax || n :? QueryExpressionSyntax
      DeclaresMore = fun _ -> false
      LineStart = fun n -> if n :? StatementSyntax || n :? ArrowExpressionClauseSyntax then Some n.SpanStart else None }

/// Whether a name under n is a local where it stands. A setter's value and an
/// extension block's receiver are declared out of the member's sight. Each
/// member's declarations are read once, its local functions' included.
let private isLocalAt (model: Lazy<SemanticModel>) =
    let members = Dictionary<SyntaxNode, string -> SyntaxNode -> bool> HashIdentity.Reference
    fun (n: SyntaxNode) ->
        let around = n.AncestorsAndSelf () |> Seq.find (fun a -> a :? MemberDeclarationSyntax)
        getOrAdd members around (fun () ->
            let maybeLocal name _ = name = "value" || around.Parent :? ExtensionBlockDeclarationSyntax
            isLocalIn localsOf (fun name position -> hidden model.Value isPrimary name position) maybeLocal around)

/// A type and those it derives from, nearest first.
let private basesOf (t: INamedTypeSymbol) = t |> Seq.unfold (fun b -> if isNull b then None else Some (b, b.BaseType))

let private derivesFrom (t: INamedTypeSymbol) (around: INamedTypeSymbol) =
    basesOf around
    |> Seq.exists (fun b -> SymbolEqualityComparer.Default.Equals (b.OriginalDefinition, t.OriginalDefinition))

/// Where n names data of the type around it, as readsData tells, and where a
/// name is no local though n declares one of that name.
let private fieldRolesOf isHidden readsData (n: SyntaxNode) =
    let own = locals n |> Set.map _.TrimStart('@')
    n.DescendantNodes ()
    |> Seq.choose (function
        | :? IdentifierNameSyntax as id -> Some (id.Identifier.ValueText, id :> SyntaxNode, reach id)
        | :? GenericNameSyntax as g when (g.Parent :? InvocationExpressionSyntax) -> Some (g.Identifier.ValueText, g, Bare)
        | _ -> None)
    |> fieldRoles isHidden own.Contains readsData

/// Whether a name reads data of the type around it, as far as its file tells:
/// data inherited or declared in another part of the type isn't seen.
let private guessData isHidden (fields: HashSet<string>) (name: string) (id: SyntaxNode) reach =
    fields.Contains name && (reach <> Bare || not (isHidden name id))

/// The names in a file that may read data of the type around them, each with
/// its place and the guess.
let dataGuesses (model: SemanticModel) (root: SyntaxNode) =
    let nodes = root.DescendantNodes () |> List.ofSeq
    let fieldsOf = fieldsByType isType ownerOf fields nodes
    let isLocal = isLocalAt (lazy model)
    [ for n in nodes do
          match n with
          | :? IdentifierNameSyntax as id when reach id <> Elsewhere && not (isNull (id.FirstAncestorOrSelf<MemberDeclarationSyntax> ())) ->
              let _, fields = fieldsOf id
              id, startPosition id, guessData (isLocal id) fields id.Identifier.ValueText id (reach id)
          | _ -> () ]

/// The property that p overrides, if it does, where it is first declared.
let rec private firstDeclared (p: IPropertySymbol) = if isNull p.OverriddenProperty then p else firstDeclared p.OverriddenProperty

/// The type that declares what name reads, if that is a field or property of
/// the type around it or one that type derives from, a primary constructor's
/// parameter included, with the file that declares it there or its assembly;
/// None where the model doesn't know the name.
let readsData (model: SemanticModel) (name: IdentifierNameSyntax) =
    let around = name.Ancestors () |> Seq.tryPick (function :? TypeDeclarationSyntax as t when isType t -> Some (model.GetDeclaredSymbol t) | _ -> None)
    let declaring (s: ISymbol) =
        around |> Option.filter (fun t -> derivesFrom s.ContainingType t || t.AllInterfaces |> Seq.exists (fun i -> SymbolEqualityComparer.Default.Equals (i.OriginalDefinition, s.ContainingType.OriginalDefinition)))
        |> Option.map (fun _ ->
            let s = match s with :? IPropertySymbol as p -> firstDeclared p :> ISymbol | _ -> s
            // several projects may compile a file, each into an assembly of its
            // own and with other parts of a partial type; generated code has a
            // relative path, which can be alike in any
            let filesOf (s: ISymbol) = s.DeclaringSyntaxReferences |> Seq.map _.SyntaxTree.FilePath |> Seq.filter System.IO.Path.IsPathRooted |> List.ofSeq
            let files = match filesOf s with [] -> filesOf s.ContainingType | files -> files
            (if files.IsEmpty then s.ContainingAssembly.Name else List.min files) + ":" + s.ContainingType.OriginalDefinition.ToDisplayString ())
    match model.GetSymbolInfo(name).Symbol with
    | null -> None
    | :? IFieldSymbol
    | :? IPropertySymbol as s -> Some (declaring s)
    | :? IParameterSymbol as p -> Some (if isPrimary p then declaring p else None)
    | _ -> Some None

/// Names that read as calls but are worked out by the compiler. An @ makes
/// any name an ordinary one, so these are compared as written.
let private compileTime = set [ "nameof" ]

/// Names in a type position that name no type of their own, as written.
let private contextualTypes = set [ "var"; "dynamic"; "nint"; "nuint"; "unmanaged"; "notnull" ]

/// What each type the file declares holds that only its name reaches: static
/// members, enum members and nested types, by type name. A delegate holds none.
let private staticsOf (nodes: SyntaxNode seq) =
    let statics = Dictionary<string, HashSet<string>> ()
    let add (name: SyntaxToken) (names: string seq) = (getOrAdd statics name.ValueText HashSet).UnionWith names
    let isStatic (m: MemberDeclarationSyntax) =
        m.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.StaticKeyword || t.IsKind SyntaxKind.ConstKeyword)
    for n in nodes do
        match n with
        | :? DelegateDeclarationSyntax as d -> add d.Identifier []
        | :? EnumDeclarationSyntax as e -> add e.Identifier (e.Members |> Seq.map _.Identifier.ValueText)
        | :? TypeDeclarationSyntax as t ->
            add t.Identifier
                [ for m in t.Members do
                        match m with
                        | :? BaseTypeDeclarationSyntax as t -> yield t.Identifier.ValueText
                        | :? DelegateDeclarationSyntax as d -> yield d.Identifier.ValueText
                        | _ when isStatic m ->
                            match m with
                            | :? MethodDeclarationSyntax as m -> yield m.Identifier.ValueText
                            | :? PropertyDeclarationSyntax as p -> yield p.Identifier.ValueText
                            | :? BaseFieldDeclarationSyntax as f -> for v in f.Declaration.Variables -> v.Identifier.ValueText
                            | _ -> ()
                        | _ -> () ]
        | _ -> ()
    statics

/// What a name under n says, other than a value: a label, the method an
/// invocation names, or a type. A namespace or containing type before a type
/// is a label, and so is the receiver of a member that a type of the file
/// declares static under that receiver's name: `Color.FromName(s)` reaches
/// the type even where a property is named Color too. A pattern or case of one
/// name reads as a constant: it is a type only where the file declares it.
let private says (statics: Dictionary<string, HashSet<string>>) (mark: SyntaxToken -> NameUse -> unit) (n: SyntaxNode) =
    match n with
    | :? SimpleNameSyntax as name when (match name.Parent with :? QualifiedNameSyntax as q -> obj.ReferenceEquals (q.Left, name) | _ -> false) -> mark name.Identifier NameUse.Label
    | :? SimpleNameSyntax as name when SyntaxFacts.IsInTypeOnlyContext name ->
        mark name.Identifier (if contextualTypes.Contains name.Identifier.Text then NameUse.Label else NameUse.TypeName)
    | :? IdentifierNameSyntax as id when namesOther id -> mark id.Identifier NameUse.Label
    | :? IdentifierNameSyntax as id when (id.Parent :? ConstantPatternSyntax || id.Parent :? CaseSwitchLabelSyntax) && statics.ContainsKey id.Identifier.ValueText ->
        mark id.Identifier NameUse.TypeName
    | :? InvocationExpressionSyntax as call ->
        match call.Expression with
        | :? SimpleNameSyntax as s when not (compileTime.Contains s.Identifier.Text) -> mark s.Identifier NameUse.Call
        | :? MemberAccessExpressionSyntax as m -> mark m.Name.Identifier NameUse.Call
        | :? MemberBindingExpressionSyntax as m -> mark m.Name.Identifier NameUse.Call
        | _ -> ()
    | :? MemberAccessExpressionSyntax as m ->
        match m.Expression with
        | :? IdentifierNameSyntax as receiver ->
            match statics.TryGetValue receiver.Identifier.ValueText with
            | true, members when members.Contains m.Name.Identifier.ValueText -> mark receiver.Identifier NameUse.Label
            | _ -> ()
        | _ -> ()
    | _ -> ()

// --- decisions and flow ---------------------------------------------------

let private decision (n: SyntaxNode) =
    match n.Kind () with
    | SyntaxKind.IfStatement -> Some "if"
    | SyntaxKind.ConditionalExpression -> Some "?:"
    | SyntaxKind.WhileStatement -> Some "while"
    | SyntaxKind.DoStatement -> Some "do"
    | SyntaxKind.ForStatement -> Some "for"
    | SyntaxKind.ForEachStatement
    | SyntaxKind.ForEachVariableStatement -> Some "foreach"
    | SyntaxKind.CatchClause -> Some "catch"
    | SyntaxKind.CaseSwitchLabel
    | SyntaxKind.CasePatternSwitchLabel -> Some "case"
    | SyntaxKind.SwitchExpressionArm ->
        let arm = n :?> SwitchExpressionArmSyntax
        if arm.Pattern :? DiscardPatternSyntax && isNull arm.WhenClause then None else Some "arm"
    | SyntaxKind.LogicalAndExpression -> Some "&&"
    | SyntaxKind.LogicalOrExpression -> Some "||"
    | SyntaxKind.CoalesceExpression -> Some "??"
    | SyntaxKind.CoalesceAssignmentExpression -> Some "??="
    | SyntaxKind.ConditionalAccessExpression -> Some "?."
    | SyntaxKind.AndPattern -> Some "and"
    | SyntaxKind.OrPattern -> Some "or"
    | _ -> None

let private decisions stop (n: SyntaxNode) = within stop n |> Seq.choose decision |> List.ofSeq

let private logical (n: SyntaxNode) =
    match n.Kind () with
    | SyntaxKind.LogicalAndExpression
    | SyntaxKind.LogicalOrExpression
    | SyntaxKind.CoalesceExpression
    | SyntaxKind.AndPattern
    | SyntaxKind.OrPattern -> true
    | _ -> false

let private loop (n: SyntaxNode) =
    n :? WhileStatementSyntax || n :? DoStatementSyntax || n :? ForStatementSyntax || n :? CommonForEachStatementSyntax

let rec private flow (stop: SyntaxNode -> bool) (n: SyntaxNode) : Flow =
    LargeStack.guard ()
    let children (x: SyntaxNode) = x.ChildNodes () |> Seq.filter (stop >> not) |> Seq.map (flow stop) |> Cognitive.sequence
    let ofNode (x: SyntaxNode) = if isNull x || stop x then Leaf else flow stop x
    match n with
    | :? IfStatementSyntax as s ->
        let elseFlow =
            match s.Else with
            | null -> Leaf
            | e -> Else (ofNode e.Statement)
        If (ofNode s.Condition, ofNode s.Statement, elseFlow)
    | :? ConditionalExpressionSyntax as c -> If (ofNode c.Condition, ofNode c.WhenTrue, Else (ofNode c.WhenFalse))
    | :? SwitchStatementSyntax as s -> Seq (ofNode s.Expression, Nest (s.Sections |> Seq.map (fun x -> children x) |> Cognitive.sequence))
    | :? SwitchExpressionSyntax as s -> Seq (ofNode s.GoverningExpression, Nest (s.Arms |> Seq.map (fun x -> children x) |> Cognitive.sequence))
    | _ when loop n -> Nest (children n)
    | :? CatchClauseSyntax -> Nest (children n)
    | _ when logical n -> if not (isNull n.Parent) && n.Parent.Kind () = n.Kind () then children n else Flat (children n)
    | :? AnonymousFunctionExpressionSyntax -> Deep (children n)
    | :? GotoStatementSyntax -> Flat Leaf
    | _ -> children n

// --- units ----------------------------------------------------------------

let private isUnitNode (n: SyntaxNode) =
    match n with
    | :? BaseMethodDeclarationSyntax as m -> not (isNull m.Body && isNull m.ExpressionBody)
    | :? LocalFunctionStatementSyntax -> true
    | :? BasePropertyDeclarationSyntax as p ->
        match p with
        | :? PropertyDeclarationSyntax as prop when not (isNull prop.ExpressionBody) -> true
        | :? IndexerDeclarationSyntax as ix when not (isNull ix.ExpressionBody) -> true
        | _ ->
            not (isNull p.AccessorList)
            && p.AccessorList.Accessors |> Seq.exists (fun a -> not (isNull a.Body && isNull a.ExpressionBody))
    | _ -> false

let private isHelper (n: SyntaxNode) = n :? LocalFunctionStatementSyntax

let private containerOf (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.choose (fun a ->
        match a with
        | :? BaseTypeDeclarationSyntax as t -> Some t.Identifier.Text
        | :? LocalFunctionStatementSyntax as l -> Some l.Identifier.Text
        | :? MethodDeclarationSyntax as m -> Some m.Identifier.Text
        | :? ConstructorDeclarationSyntax as c -> Some c.Identifier.Text
        | _ -> None)
    |> Seq.rev
    |> String.concat "."

let private attributes (n: SyntaxNode) =
    match n with
    | :? MemberDeclarationSyntax as m -> m.AttributeLists |> Seq.collect _.Attributes |> Seq.map (fun a -> attributeName (a.Name.ToString ())) |> List.ofSeq
    | :? LocalFunctionStatementSyntax as l -> l.AttributeLists |> Seq.collect _.Attributes |> Seq.map (fun a -> attributeName (a.Name.ToString ())) |> List.ofSeq
    | _ -> []

let private modifiers (n: SyntaxNode) =
    match n with
    | :? MemberDeclarationSyntax as m -> m.Modifiers |> Seq.map _.Text |> Set.ofSeq
    | :? LocalFunctionStatementSyntax as l -> l.Modifiers |> Seq.map _.Text |> Set.ofSeq
    | _ -> Set.empty

let private accessModifiers = set [ "public"; "protected"; "internal"; "private" ]

let private inInterface (n: SyntaxNode) = n.Parent :? InterfaceDeclarationSyntax

let private isPrivate (n: SyntaxNode) =
    match n with
    | :? LocalFunctionStatementSyntax -> true
    | _ ->
        let ms = modifiers n
        ms.Contains "private" && not (ms.Contains "protected")
        || Set.intersect ms accessModifiers |> Set.isEmpty && not (inInterface n)

let private nameAndKind (n: SyntaxNode) =
    match n with
    | :? MethodDeclarationSyntax as m -> m.Identifier.Text, DefinitionKind.Method
    | :? ConstructorDeclarationSyntax as c -> c.Identifier.Text, DefinitionKind.Constructor
    | :? DestructorDeclarationSyntax as d -> "~" + d.Identifier.Text, DefinitionKind.Finalizer
    | :? OperatorDeclarationSyntax as o -> "operator " + o.OperatorToken.Text, DefinitionKind.Operator
    | :? ConversionOperatorDeclarationSyntax as c -> "operator " + c.Type.ToString (), DefinitionKind.Operator
    | :? LocalFunctionStatementSyntax as l -> l.Identifier.Text, DefinitionKind.LocalFunction
    | :? PropertyDeclarationSyntax as p -> p.Identifier.Text, DefinitionKind.Property
    | :? IndexerDeclarationSyntax -> "this[]", DefinitionKind.Indexer
    | :? EventDeclarationSyntax as e -> e.Identifier.Text, DefinitionKind.Event
    | _ -> n.Kind().ToString (), DefinitionKind.Member

let private paramCount (n: SyntaxNode) =
    match n with
    | :? BaseMethodDeclarationSyntax as m -> m.ParameterList.Parameters.Count
    | :? LocalFunctionStatementSyntax as l -> l.ParameterList.Parameters.Count
    | :? IndexerDeclarationSyntax as i -> i.ParameterList.Parameters.Count
    | _ -> 0

let private pinnedNames = set [ "Main"; "Dispose"; "DisposeAsync"; "ToString"; "Equals"; "GetHashCode"; "CompareTo" ]

let private pinned (n: SyntaxNode) name =
    let ms = modifiers n
    let explicitInterface =
        match n with
        | :? MethodDeclarationSyntax as m -> not (isNull m.ExplicitInterfaceSpecifier)
        | _ -> false
    let typeHasBase =
        match n.Parent with
        | :? TypeDeclarationSyntax as t -> not (isNull t.BaseList)
        | _ -> false
    not (List.isEmpty (attributes n))
    || [ "override"; "abstract"; "extern"; "partial" ] |> List.exists ms.Contains
    || explicitInterface
    || inInterface n
    || pinnedNames.Contains name
    || (typeHasBase && not (isPrivate n))

let private lloc stop (n: SyntaxNode) =
    within stop n
    |> Seq.filter (fun x -> (x :? StatementSyntax && not (x :? BlockSyntax)) || x :? ArrowExpressionClauseSyntax)
    |> Seq.length

/// The token naming a declaration: it names the declaration, it refers to nothing.
let private declaredToken (n: SyntaxNode) =
    match n with
    | :? MethodDeclarationSyntax as m -> Some m.Identifier
    | :? ConstructorDeclarationSyntax as c -> Some c.Identifier
    | :? DestructorDeclarationSyntax as d -> Some d.Identifier
    | :? LocalFunctionStatementSyntax as l -> Some l.Identifier
    | :? PropertyDeclarationSyntax as p -> Some p.Identifier
    | :? EventDeclarationSyntax as e -> Some e.Identifier
    | _ -> None

// --- tests ----------------------------------------------------------------

let private argumentText (a: AttributeArgumentSyntax) =
    let name =
        match a.NameEquals, a.NameColon with
        | null, null -> None
        | null, c -> Some c.Name.Identifier.ValueText
        | e, _ -> Some e.Name.Identifier.ValueText
    { Name = name
      Text =
        match a.Expression with
        | :? LiteralExpressionSyntax as l -> l.Token.ValueText
        | e -> e.ToString ()
      IsNull = a.Expression.IsKind SyntaxKind.NullLiteralExpression }

let rec private isLiteral (e: ExpressionSyntax) =
    match e with
    | :? LiteralExpressionSyntax
    | :? DefaultExpressionSyntax -> true
    | :? ParenthesizedExpressionSyntax as p -> isLiteral p.Expression
    | :? PrefixUnaryExpressionSyntax as u ->
        (u.IsKind SyntaxKind.UnaryMinusExpression || u.IsKind SyntaxKind.UnaryPlusExpression) && u.Operand.IsKind SyntaxKind.NumericLiteralExpression
    | _ -> false

let private tests: RoslynTests.Reader =
    { Language = SourceLanguage.CSharp
      Namespace = function :? BaseNamespaceDeclarationSyntax as ns -> Some (RoslynTests.decoded ns.Name) | _ -> None
      Type =
        function
        | :? TypeDeclarationSyntax as t ->
            match t.TypeParameterList with
            | null -> Some t.Identifier.ValueText
            | ps -> Some $"{t.Identifier.ValueText}`{ps.Parameters.Count}"
        | _ -> None
      Attributes =
        function
        | :? MemberDeclarationSyntax as m ->
            [ for a in m.AttributeLists |> Seq.collect _.Attributes ->
                  attributeName (a.Name.ToString ()), (match a.ArgumentList with null -> [] | l -> [ for x in l.Arguments -> argumentText x ]) ]
        | _ -> []
      Invoked =
        function
        | :? InvocationExpressionSyntax as i ->
            let name =
                match i.Expression with
                | :? MemberAccessExpressionSyntax as m -> m.Name.Identifier.ValueText
                | :? MemberBindingExpressionSyntax as m -> m.Name.Identifier.ValueText
                | :? SimpleNameSyntax as s -> s.Identifier.ValueText
                | _ -> ""
            Some (i.Expression :> SyntaxNode, name)
        | _ -> None
      Arguments =
        function
        | :? InvocationExpressionSyntax as i ->
            [ for a in i.ArgumentList.Arguments -> { Text = a.ToString (); Literal = isNull a.NameColon && isLiteral a.Expression } ]
        | _ -> []
      Local =
        function
        | :? LocalFunctionStatementSyntax as l -> Some l.Identifier.ValueText
        | _ -> None
      Identifier = fun t -> t.IsKind SyntaxKind.IdentifierToken
      Empty =
        function
        | :? BaseMethodDeclarationSyntax as m -> isNull m.ExpressionBody && not (isNull m.Body) && m.Body.Statements.Count = 0
        | _ -> false
      Extends =
        fun parent child ->
            match parent with
            | :? MemberAccessExpressionSyntax as m -> obj.ReferenceEquals (m.Expression, child)
            | :? InvocationExpressionSyntax as i -> obj.ReferenceEquals (i.Expression, child)
            | :? AwaitExpressionSyntax -> true
            | _ -> false }

/// The nodes a definition's body is: its block or arrow's expression, or its accessors'.
let private bodyNodes (n: SyntaxNode) : SyntaxNode list =
    let inside (block: BlockSyntax) (arrow: ArrowExpressionClauseSyntax) : SyntaxNode list =
        match block, arrow with
        | null, null -> []
        | null, arrow -> [ arrow.Expression ]
        | block, _ -> [ block ]
    let accessors (list: AccessorListSyntax) =
        match list with
        | null -> []
        | list -> list.Accessors |> List.ofSeq |> List.collect (fun a -> inside a.Body a.ExpressionBody)
    match n with
    | :? BaseMethodDeclarationSyntax as m -> inside m.Body m.ExpressionBody
    | :? LocalFunctionStatementSyntax as l -> inside l.Body l.ExpressionBody
    | :? PropertyDeclarationSyntax as p -> inside null p.ExpressionBody @ accessors p.AccessorList
    | :? IndexerDeclarationSyntax as i -> inside null i.ExpressionBody @ accessors i.AccessorList
    | :? BasePropertyDeclarationSyntax as p -> accessors p.AccessorList
    | _ -> []

/// The spans of a definition's body: inside its braces, or its arrow's
/// expression. A block of one return or expression statement reads as the
/// arrow it could be.
let private bodySpans (n: SyntaxNode) : Text.TextSpan list =
    bodyNodes n
    |> List.map (function
        | :? BlockSyntax as block when block.Statements.Count = 1 ->
            match block.Statements[0] with
            | :? ReturnStatementSyntax as r when not (isNull r.Expression) -> r.Expression.Span
            | :? ExpressionStatementSyntax as e -> e.Expression.Span
            | _ -> Text.TextSpan.FromBounds (block.OpenBraceToken.Span.End, block.CloseBraceToken.SpanStart)
        | :? BlockSyntax as block -> Text.TextSpan.FromBounds (block.OpenBraceToken.Span.End, block.CloseBraceToken.SpanStart)
        | expression -> expression.Span)

let private bodyCode (helperSpans: Text.TextSpan list) (n: SyntaxNode) =
    let body = bodySpans n
    n.DescendantTokens ()
    |> Seq.filter (fun t -> not t.IsMissing && body |> List.exists (fun s -> s.Contains t.Span))
    |> Seq.filter (fun t -> helperSpans |> List.forall (fun s -> not (s.Contains t.Span)))
    |> Seq.map token

/// A name, cast or not, or a path of names from one, from this or base or from a
/// type's keyword, by . or ?.
let rec private isPath (e: ExpressionSyntax) =
    match e with
    | :? NameSyntax
    | :? PredefinedTypeSyntax
    | :? ThisExpressionSyntax
    | :? BaseExpressionSyntax -> true
    | :? MemberAccessExpressionSyntax as m -> m.IsKind SyntaxKind.SimpleMemberAccessExpression && isPath m.Expression
    | :? ParenthesizedExpressionSyntax as p -> isPath p.Expression
    | :? CastExpressionSyntax as c -> isPath c.Expression
    | :? BinaryExpressionSyntax as b -> b.IsKind SyntaxKind.AsExpression && isPath b.Left
    | :? ConditionalAccessExpressionSyntax as c -> isPath c.Expression && isPath c.WhenNotNull
    | :? MemberBindingExpressionSyntax -> true
    | :? PostfixUnaryExpressionSyntax as p -> p.IsKind SyntaxKind.SuppressNullableWarningExpression && isPath p.Operand
    | _ -> false

let private callsNameof (call: InvocationExpressionSyntax) =
    match call.Expression with
    | :? IdentifierNameSyntax as i -> compileTime.Contains i.Identifier.Text
    | _ -> false

/// An argument that computes nothing: ParsedUnit.Forwards lists them.
let rec private isPlain (e: ExpressionSyntax) =
    LargeStack.guard ()
    match e with
    | :? LiteralExpressionSyntax
    | :? DefaultExpressionSyntax
    | :? TypeOfExpressionSyntax
    | :? SizeOfExpressionSyntax
    | :? DeclarationExpressionSyntax -> true
    | :? InterpolatedStringExpressionSyntax as i -> i.Contents |> Seq.forall (fun c -> c :? InterpolatedStringTextSyntax)
    | :? CastExpressionSyntax as c -> isPlain c.Expression
    | :? BinaryExpressionSyntax as b -> b.IsKind SyntaxKind.AsExpression && isPlain b.Left
    | :? ParenthesizedExpressionSyntax as p -> isPlain p.Expression
    | :? CheckedExpressionSyntax as c -> isPlain c.Expression
    | :? PostfixUnaryExpressionSyntax as p when p.IsKind SyntaxKind.SuppressNullableWarningExpression -> isPlain p.Operand
    | :? PrefixUnaryExpressionSyntax as p -> p.IsKind SyntaxKind.UnaryMinusExpression && p.Operand :? LiteralExpressionSyntax
    | :? TupleExpressionSyntax as t -> t.Arguments |> Seq.forall (fun a -> isPlain a.Expression)
    | :? InvocationExpressionSyntax as call -> callsNameof call
    | _ -> isPath e

let rec private isForwardedCall (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> isForwardedCall p.Expression
    | :? CastExpressionSyntax as c -> isForwardedCall c.Expression
    | :? BinaryExpressionSyntax as b -> b.IsKind SyntaxKind.AsExpression && isForwardedCall b.Left
    | :? CheckedExpressionSyntax as c -> isForwardedCall c.Expression
    | :? ConditionalAccessExpressionSyntax as c -> isPath c.Expression && isForwardedCall c.WhenNotNull
    | :? AwaitExpressionSyntax as a -> isForwardedCall a.Expression
    | :? RefExpressionSyntax as r -> isForwardedCall r.Expression
    | :? PostfixUnaryExpressionSyntax as p when p.IsKind SyntaxKind.SuppressNullableWarningExpression -> isForwardedCall p.Operand
    | :? InvocationExpressionSyntax as call -> not (callsNameof call) && isPath call.Expression && call.ArgumentList.Arguments |> Seq.forall (fun a -> isPlain a.Expression)
    | _ -> false

let private forwards (n: SyntaxNode) =
    match bodyNodes n with
    | [ :? BlockSyntax as block ] ->
        match block.Statements |> Seq.filter (fun s -> not (s :? LocalFunctionStatementSyntax || s :? EmptyStatementSyntax)) |> List.ofSeq with
        | [ :? ReturnStatementSyntax as r ] -> not (isNull r.Expression) && isForwardedCall r.Expression
        | [ :? ExpressionStatementSyntax as e ] -> isForwardedCall e.Expression
        | [ :? ExpressionStatementSyntax as e; :? ReturnStatementSyntax as r ] -> isNull r.Expression && isForwardedCall e.Expression
        | _ -> false
    | [ :? ExpressionSyntax as e ] -> isForwardedCall e
    | _ -> false

// --- terms ----------------------------------------------------------------

/// The identifier a node declares a local with, if it declares one.
let private binderToken (n: SyntaxNode) =
    match n with
    | :? VariableDeclaratorSyntax as v -> Some v.Identifier
    | :? SingleVariableDesignationSyntax as d -> Some d.Identifier
    | :? ForEachStatementSyntax as f -> Some f.Identifier
    | :? CatchDeclarationSyntax as c -> Some c.Identifier
    | :? ParameterSyntax as p -> Some p.Identifier
    | :? FromClauseSyntax as q -> Some q.Identifier
    | :? LetClauseSyntax as q -> Some q.Identifier
    | :? JoinClauseSyntax as q -> Some q.Identifier
    | :? JoinIntoClauseSyntax as q -> Some q.Identifier
    | :? QueryContinuationSyntax as q -> Some q.Identifier
    | _ -> None

let private jumps =
    set [ SyntaxKind.ReturnStatement
          SyntaxKind.BreakStatement
          SyntaxKind.ContinueStatement
          SyntaxKind.GotoStatement
          SyntaxKind.GotoCaseStatement
          SyntaxKind.GotoDefaultStatement
          SyntaxKind.YieldReturnStatement
          SyntaxKind.YieldBreakStatement ]

let private wrappers =
    set [ SyntaxKind.ArgumentList
          SyntaxKind.BracketedArgumentList
          SyntaxKind.Argument
          SyntaxKind.ExpressionStatement
          SyntaxKind.EqualsValueClause
          SyntaxKind.ElseClause ]

/// Statements that can't be pulled out on their own, whatever they hold.
let private unmovable =
    set [ SyntaxKind.LocalDeclarationStatement
          SyntaxKind.Block
          SyntaxKind.LabeledStatement
          SyntaxKind.LocalFunctionStatement
          SyntaxKind.EmptyStatement ]

let private isIncrement (n: SyntaxNode) =
    n.IsKind SyntaxKind.PreIncrementExpression || n.IsKind SyntaxKind.PreDecrementExpression
    || n.IsKind SyntaxKind.PostIncrementExpression || n.IsKind SyntaxKind.PostDecrementExpression
    || n.IsKind SyntaxKind.AddressOfExpression

let private isNameof (a: ArgumentSyntax) =
    match a.Parent with
    | :? ArgumentListSyntax as l ->
        match l.Parent with
        | :? InvocationExpressionSyntax as i -> i.Expression.ToString () = "nameof"
        | _ -> false
    | _ -> false

/// Is a a target of a deconstruction, as lo is in (lo, hi) = Split ()?
let rec private deconstructed (a: ArgumentSyntax) =
    match a.Parent with
    | :? TupleExpressionSyntax as t ->
        match t.Parent with
        | :? AssignmentExpressionSyntax as s -> obj.ReferenceEquals (s.Left, t)
        | :? ForEachVariableStatementSyntax as f -> obj.ReferenceEquals (f.Variable, t)
        | :? ArgumentSyntax as outer -> deconstructed outer
        | _ -> false
    | _ -> false

/// Could a parameter stand where e stands: is it a value, not a name, a type,
/// a constant, something written to or a statement?
let private valuePosition (e: SyntaxNode) =
    match e with
    | :? ExpressionSyntax as x when not (SyntaxFacts.IsInNamespaceOrTypeContext x) ->
        match e.Parent with
        | :? MemberAccessExpressionSyntax as m -> not (obj.ReferenceEquals (m.Name, e))
        | :? InvocationExpressionSyntax as i -> not (obj.ReferenceEquals (i.Expression, e))
        | :? AssignmentExpressionSyntax as a -> not (obj.ReferenceEquals (a.Left, e))
        | :? ArgumentSyntax as a -> a.RefKindKeyword.IsKind SyntaxKind.None && not (isNameof a) && not (deconstructed a)
        | :? MemberBindingExpressionSyntax
        | :? ExpressionStatementSyntax
        | :? CaseSwitchLabelSyntax
        | :? ConstantPatternSyntax
        | :? AttributeArgumentSyntax
        | :? NameColonSyntax
        | :? NameEqualsSyntax
        | :? QualifiedNameSyntax
        | :? DeclarationExpressionSyntax -> false
        | p -> not (isIncrement p)
    | _ -> false

/// Kinds whose own code runs nothing, or what Assumption says.
let private conducts =
    let plain =
        [ // statements and their parts, which only order the code in them
          SyntaxKind.Block; SyntaxKind.ExpressionStatement; SyntaxKind.LocalDeclarationStatement; SyntaxKind.EmptyStatement
          SyntaxKind.IfStatement; SyntaxKind.ElseClause; SyntaxKind.WhileStatement; SyntaxKind.DoStatement; SyntaxKind.ForStatement
          SyntaxKind.ReturnStatement; SyntaxKind.BreakStatement; SyntaxKind.ContinueStatement; SyntaxKind.GotoStatement
          SyntaxKind.GotoCaseStatement; SyntaxKind.GotoDefaultStatement; SyntaxKind.LabeledStatement
          SyntaxKind.YieldBreakStatement; SyntaxKind.ThrowStatement; SyntaxKind.ThrowExpression
          SyntaxKind.TryStatement; SyntaxKind.CatchClause; SyntaxKind.CatchDeclaration; SyntaxKind.CatchFilterClause; SyntaxKind.FinallyClause
          SyntaxKind.CheckedStatement; SyntaxKind.UncheckedStatement; SyntaxKind.UnsafeStatement
          SyntaxKind.SwitchStatement; SyntaxKind.SwitchSection; SyntaxKind.CaseSwitchLabel; SyntaxKind.DefaultSwitchLabel
          SyntaxKind.CasePatternSwitchLabel; SyntaxKind.WhenClause; SyntaxKind.SwitchExpression; SyntaxKind.SwitchExpressionArm
          SyntaxKind.LocalFunctionStatement
          // declarations and arguments, which only name or pass values
          SyntaxKind.VariableDeclaration; SyntaxKind.VariableDeclarator; SyntaxKind.EqualsValueClause; SyntaxKind.ArrowExpressionClause
          SyntaxKind.ArgumentList; SyntaxKind.BracketedArgumentList; SyntaxKind.Argument; SyntaxKind.NameColon; SyntaxKind.NameEquals
          SyntaxKind.ExpressionColon; SyntaxKind.SingleVariableDesignation; SyntaxKind.DiscardDesignation
          SyntaxKind.ParenthesizedVariableDesignation; SyntaxKind.DeclarationExpression; SyntaxKind.ParameterList; SyntaxKind.Parameter
          SyntaxKind.TypeArgumentList; SyntaxKind.ArrayRankSpecifier; SyntaxKind.OmittedArraySizeExpression; SyntaxKind.OmittedTypeArgument
          // values the language makes without calling user code
          SyntaxKind.ParenthesizedExpression; SyntaxKind.TupleExpression; SyntaxKind.NumericLiteralExpression
          SyntaxKind.StringLiteralExpression; SyntaxKind.Utf8StringLiteralExpression; SyntaxKind.CharacterLiteralExpression
          SyntaxKind.TrueLiteralExpression; SyntaxKind.FalseLiteralExpression; SyntaxKind.NullLiteralExpression
          SyntaxKind.DefaultLiteralExpression; SyntaxKind.DefaultExpression; SyntaxKind.TypeOfExpression; SyntaxKind.SizeOfExpression
          SyntaxKind.ThisExpression; SyntaxKind.BaseExpression; SyntaxKind.AnonymousMethodExpression
          SyntaxKind.SimpleLambdaExpression; SyntaxKind.ParenthesizedLambdaExpression
          SyntaxKind.AnonymousObjectCreationExpression; SyntaxKind.AnonymousObjectMemberDeclarator
          SyntaxKind.ArrayCreationExpression; SyntaxKind.ImplicitArrayCreationExpression; SyntaxKind.StackAllocArrayCreationExpression
          SyntaxKind.ImplicitStackAllocArrayCreationExpression; SyntaxKind.ArrayInitializerExpression; SyntaxKind.ObjectInitializerExpression
          SyntaxKind.ConditionalExpression; SyntaxKind.CoalesceExpression; SyntaxKind.IsExpression; SyntaxKind.AsExpression
          SyntaxKind.IsPatternExpression; SyntaxKind.CheckedExpression; SyntaxKind.UncheckedExpression; SyntaxKind.IndexExpression
          SyntaxKind.RangeExpression; SyntaxKind.RefExpression
          // patterns that test a type or compare with a constant
          SyntaxKind.DeclarationPattern; SyntaxKind.ConstantPattern; SyntaxKind.DiscardPattern; SyntaxKind.VarPattern; SyntaxKind.TypePattern
          SyntaxKind.NotPattern; SyntaxKind.AndPattern; SyntaxKind.OrPattern; SyntaxKind.ParenthesizedPattern; SyntaxKind.RelationalPattern ]
    let assumed =
        [ Assumption.Getter,
          [ SyntaxKind.IdentifierName; SyntaxKind.GenericName; SyntaxKind.QualifiedName; SyntaxKind.AliasQualifiedName
            SyntaxKind.SimpleMemberAccessExpression; SyntaxKind.PointerMemberAccessExpression; SyntaxKind.ElementAccessExpression
            SyntaxKind.ConditionalAccessExpression; SyntaxKind.MemberBindingExpression; SyntaxKind.ElementBindingExpression
            SyntaxKind.RecursivePattern; SyntaxKind.PropertyPatternClause; SyntaxKind.Subpattern; SyntaxKind.ListPattern; SyntaxKind.SlicePattern ]
          Assumption.Setter, [ SyntaxKind.SimpleAssignmentExpression; SyntaxKind.ImplicitElementAccess ]
          Assumption.Operator,
          [ SyntaxKind.AddAssignmentExpression; SyntaxKind.SubtractAssignmentExpression; SyntaxKind.MultiplyAssignmentExpression
            SyntaxKind.DivideAssignmentExpression; SyntaxKind.ModuloAssignmentExpression; SyntaxKind.AndAssignmentExpression
            SyntaxKind.OrAssignmentExpression; SyntaxKind.ExclusiveOrAssignmentExpression; SyntaxKind.LeftShiftAssignmentExpression
            SyntaxKind.RightShiftAssignmentExpression; SyntaxKind.UnsignedRightShiftAssignmentExpression; SyntaxKind.CoalesceAssignmentExpression
            SyntaxKind.PreIncrementExpression; SyntaxKind.PreDecrementExpression; SyntaxKind.PostIncrementExpression; SyntaxKind.PostDecrementExpression
            SyntaxKind.AddExpression; SyntaxKind.SubtractExpression; SyntaxKind.MultiplyExpression; SyntaxKind.DivideExpression
            SyntaxKind.ModuloExpression; SyntaxKind.LeftShiftExpression; SyntaxKind.RightShiftExpression; SyntaxKind.UnsignedRightShiftExpression
            SyntaxKind.LogicalOrExpression; SyntaxKind.LogicalAndExpression; SyntaxKind.BitwiseOrExpression; SyntaxKind.BitwiseAndExpression
            SyntaxKind.ExclusiveOrExpression; SyntaxKind.EqualsExpression; SyntaxKind.NotEqualsExpression; SyntaxKind.LessThanExpression
            SyntaxKind.LessThanOrEqualExpression; SyntaxKind.GreaterThanExpression; SyntaxKind.GreaterThanOrEqualExpression
            SyntaxKind.UnaryPlusExpression; SyntaxKind.UnaryMinusExpression; SyntaxKind.BitwiseNotExpression; SyntaxKind.LogicalNotExpression
            SyntaxKind.AddressOfExpression; SyntaxKind.PointerIndirectionExpression ]
          Assumption.Conversion,
          [ SyntaxKind.CastExpression; SyntaxKind.InterpolatedStringExpression; SyntaxKind.Interpolation; SyntaxKind.InterpolatedStringText
            SyntaxKind.InterpolationAlignmentClause; SyntaxKind.InterpolationFormatClause ] ]
    dict
        [ for k in plain -> k, Plain
          for a, kinds in assumed do
              for k in kinds -> k, Assumed a ]

/// Is n a call of nameof, which only names what it is handed?
let private isNameofCall (n: SyntaxNode) =
    match n with
    | :? InvocationExpressionSyntax as call -> callsNameof call
    | _ -> false

/// Does assigning value to target call a Deconstruct? Not where a tuple
/// written out meets targets one by one.
let rec private takesApart (target: SyntaxNode) (value: SyntaxNode) =
    LargeStack.guard ()
    let parts: SyntaxNode list voption =
        match target with
        | :? TupleExpressionSyntax as t -> ValueSome [ for a in t.Arguments -> a.Expression ]
        | :? DeclarationExpressionSyntax as d when (d.Designation :? ParenthesizedVariableDesignationSyntax) -> ValueSome [ for v in (d.Designation :?> ParenthesizedVariableDesignationSyntax).Variables -> v ]
        | :? ParenthesizedVariableDesignationSyntax as p -> ValueSome [ for v in p.Variables -> v ]
        | _ -> ValueNone
    match parts, value with
    | ValueNone, _ -> false
    | _, (:? ParenthesizedExpressionSyntax as p) -> takesApart target p.Expression
    | ValueSome ps, (:? TupleExpressionSyntax as t) when t.Arguments.Count = ps.Length -> Seq.exists2 (fun p (a: ArgumentSyntax) -> takesApart p a.Expression) ps t.Arguments
    | _ -> true

/// What a node's own code does. Calls, creations, awaits, yields, enumerations,
/// disposals, locks, queries, collection expressions, deconstructions and any
/// kind not listed run code the tool can't see.
let private conductOf (n: SyntaxNode) =
    match n with
    | _ when isNameofCall n -> Naming
    | :? LocalDeclarationStatementSyntax as d when not (d.UsingKeyword.IsKind SyntaxKind.None) -> Unseen
    | :? AssignmentExpressionSyntax as a when takesApart a.Left a.Right -> Unseen
    | :? IsPatternExpressionSyntax
    | :? SwitchExpressionSyntax
    | :? SwitchStatementSyntax when n.DescendantNodes (fun d -> not (d :? StatementSyntax && not (obj.ReferenceEquals (d, n)))) |> Seq.exists (fun d -> d :? PositionalPatternClauseSyntax) -> Unseen
    | :? TypeSyntax when not (n :? NameSyntax) -> Plain
    | _ -> FSharpPlus.Dict.tryGetValue (n.Kind ()) conducts |> Option.defaultValue Unseen

/// May the language itself throw where n stands: at a value no arm of a
/// switch takes, at an overflow or at an array's size?
let private checks (n: SyntaxNode) =
    match n with
    | :? SwitchExpressionSyntax as s -> not (s.Arms |> Seq.exists (fun a -> isNull a.WhenClause && a.Pattern :? DiscardPatternSyntax))
    | _ ->
        n.IsKind SyntaxKind.CheckedExpression || n.IsKind SyntaxKind.CheckedStatement
        || n.IsKind SyntaxKind.ArrayCreationExpression || n.IsKind SyntaxKind.StackAllocArrayCreationExpression

/// How code uses the place an expression starts from.
type private Use =
    | Read
    | Rebind
    | Mutate

let private isStep (n: SyntaxNode) = isIncrement n && not (n.IsKind SyntaxKind.AddressOfExpression)

/// Does code after a ?. write through what it reaches, as .b.Run() does in
/// a?.b.Run()? The ?.'s target is no operand of that code, which can't reach it.
let private changesThrough (e: ExpressionSyntax) =
    e.DescendantNodesAndSelf () |> Seq.exists (fun d -> conductOf d = Unseen || d :? AssignmentExpressionSyntax || isStep d)

let private delegateCalls = set [ "Invoke"; "DynamicInvoke"; "BeginInvoke" ]

/// Does a call invoke a method of a receiver, rather than one of this or a delegate?
let private onReceiver (call: InvocationExpressionSyntax) =
    match call.Expression with
    | :? MemberAccessExpressionSyntax as m -> not (m.Expression :? ThisExpressionSyntax) && not (delegateCalls.Contains m.Name.Identifier.ValueText)
    | :? MemberBindingExpressionSyntax as m -> not (delegateCalls.Contains m.Name.Identifier.ValueText)
    | _ -> false

/// How the code around e uses the place e starts, through members and
/// elements of it, and through any expression that may hand on what e holds:
/// o.Total = 0 mutates o, x = 0 rebinds x, and (a ?? b).Total = 0 mutates a
/// and b. What unseen code is handed, it may mutate: conductOf says which code
/// that is.
let rec private useOf (e: SyntaxNode) (through: bool) =
    let is (x: SyntaxNode) = obj.ReferenceEquals (x, e)
    let changed = if through then Mutate else Rebind
    match e.Parent with
    | :? ParenthesizedExpressionSyntax as p -> useOf p through
    | :? MemberAccessExpressionSyntax as m when is m.Expression -> useOf m true
    | :? ElementAccessExpressionSyntax as a when is a.Expression -> useOf a true
    | :? ConditionalAccessExpressionSyntax as c when is c.Expression -> if changesThrough c.WhenNotNull then Mutate else useOf c true
    | :? AssignmentExpressionSyntax as a when is a.Left -> changed
    | p when isStep p -> changed
    | :? ArgumentSyntax as a when a.RefKindKeyword.IsKind SyntaxKind.RefKeyword || a.RefKindKeyword.IsKind SyntaxKind.OutKeyword || deconstructed a -> changed
    | :? ArgumentSyntax as a when (a.Parent :? TupleExpressionSyntax) -> useOf a.Parent through
    | :? SwitchExpressionArmSyntax as a when is a.Expression -> useOf a.Parent through
    | :? AnonymousObjectMemberDeclaratorSyntax as a -> useOf a.Parent through
    // these make values of their own
    | :? AnonymousFunctionExpressionSyntax -> Read
    | :? ConditionalExpressionSyntax as c when is c.Condition -> Read
    | :? SwitchExpressionSyntax as s when is s.GoverningExpression -> Read
    | :? BinaryExpressionSyntax as b when not (b.IsKind SyntaxKind.AsExpression || b.IsKind SyntaxKind.CoalesceExpression) -> Read
    | :? PrefixUnaryExpressionSyntax as p when not (p.IsKind SyntaxKind.AddressOfExpression || p.IsKind SyntaxKind.PointerIndirectionExpression) -> Read
    | :? PrefixUnaryExpressionSyntax as p -> useOf p true
    | :? ExpressionSyntax as p -> useOf p through
    | _ -> Read

/// What a name that is no local stands for, as far as its file tells.
type private Named =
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

let rec private isOwn (t: INamedTypeSymbol) (around: INamedTypeSymbol) =
    not (isNull around) && (derivesFrom t around || isOwn t around.ContainingType)

/// The innermost type a path leads to from a namespace or a type, n, as
/// Ns.Cfg.Inner.Count does from Ns or Cfg to Ns.Cfg.Inner. sees tells whether
/// the code there may use a symbol.
let rec private typeUnder (sees: ISymbol -> bool) (from: INamespaceOrTypeSymbol) (n: SyntaxNode) : INamedTypeSymbol option =
    LargeStack.guard ()
    let step: struct (SimpleNameSyntax * SyntaxNode) option =
        match n.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Expression, n) -> Some (struct (m.Name, m))
        | :? AliasQualifiedNameSyntax as q when obj.ReferenceEquals (q.Alias, n) -> Some (struct (q.Name, q))
        // the name after a :: is followed on from there too
        | :? AliasQualifiedNameSyntax as q ->
            match q.Parent with
            | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Expression, q) -> Some (struct (m.Name, m))
            | _ -> None
        | _ -> None
    let inner =
        step
        |> Option.bind (fun (struct (name, path)) ->
            let holders =
                match from with
                | :? INamedTypeSymbol as t -> Seq.append (basesOf t) t.AllInterfaces |> Seq.cast<INamespaceOrTypeSymbol>
                | _ -> Seq.singleton from
            holders
            |> Seq.collect _.GetMembers(name.Identifier.ValueText)
            // the nearest hides the others, a property or field of the name too,
            // but not one out of the code's reach
            |> Seq.filter sees
            |> Seq.tryFind (function :? INamedTypeSymbol as t -> t.Arity = name.Arity | _ -> name.Arity = 0)
            |> Option.bind (function
                | :? INamespaceOrTypeSymbol as s -> typeUnder sees s path
                | _ -> None))
    inner |> Option.orElse (match from with :? INamedTypeSymbol as t -> Some t | _ -> None)

/// What names stand for in a file, by the type around them, each asked of the model once.
let private namedIn (model: Lazy<SemanticModel>) =
    // each with the namespace or type it names, if one, which a path may lead on from
    let answers = System.Collections.Generic.Dictionary<struct (int * string * int), struct (Named * INamespaceOrTypeSymbol option)> ()
    // a generic type's members are one place whatever its arguments
    let other (t: INamedTypeSymbol) = OtherType (t.OriginalDefinition.ToDisplayString ())
    let symbolOf (around: TypeDeclarationSyntax) = if isNull around then null else model.Value.GetDeclaredSymbol around
    let typed around (t: INamedTypeSymbol) = if isOwn t (symbolOf around) then OwnType else other t
    let ask (around: TypeDeclarationSyntax) position name arity =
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
        let around = n.Ancestors () |> Seq.tryPick tryUnbox<TypeDeclarationSyntax> |> Option.toObj
        // past the type's brace its members are in scope, and no member's locals
        let position = if isNull around || around.OpenBraceToken.IsKind SyntaxKind.None then n.SpanStart else around.OpenBraceToken.Span.End
        let struct (answer, found) = getOrAdd answers (struct (position, name, arity)) (fun () -> ask around position name arity)
        let from =
            match n with
            | :? IdentifierNameSyntax as i when i.Identifier.IsKind SyntaxKind.GlobalKeyword -> Some (model.Value.Compilation.GlobalNamespace :> INamespaceOrTypeSymbol)
            | _ -> found
        let sees (s: ISymbol) =
            match symbolOf around with
            | null -> s.DeclaredAccessibility <> Accessibility.Private
            | own -> model.Value.Compilation.IsSymbolAccessibleWithin (s, own)
        match from |> Option.bind (fun from -> typeUnder sees from n) with
        | Some t when not (obj.ReferenceEquals (t, from.Value)) -> typed around t
        | _ -> answer

/// The names of the local functions of the member around a local function, each
/// member read once; None for any other definition.
let private siblingsIn () =
    let namesIn: SyntaxNode -> Set<string> =
        FSharpPlus.Memoization.memoizeN (fun around ->
            around.DescendantNodes () |> Seq.choose (function :? LocalFunctionStatementSyntax as f -> Some f.Identifier.ValueText | _ -> None) |> Set.ofSeq)
    function
    | (n: SyntaxNode) when (n :? LocalFunctionStatementSyntax) -> n.Ancestors () |> Seq.find (fun a -> a :? MemberDeclarationSyntax) |> namesIn |> Some
    | _ -> None

/// Could the name at n be a method handed on as a delegate, going by where it
/// stands? Not where its value is computed with, called, written or reached into.
let private mayBeMethodGroup (n: SyntaxNode) =
    let is (x: SyntaxNode) = obj.ReferenceEquals (x, n)
    match n.Parent with
    | :? MemberAccessExpressionSyntax
    | :? InvocationExpressionSyntax
    | :? ElementAccessExpressionSyntax
    | :? ConditionalAccessExpressionSyntax
    | :? IsPatternExpressionSyntax
    | :? InterpolationSyntax -> false
    | :? PrefixUnaryExpressionSyntax as p -> p.IsKind SyntaxKind.AddressOfExpression
    | :? PostfixUnaryExpressionSyntax as p -> p.IsKind SyntaxKind.SuppressNullableWarningExpression
    // + and - put delegates together
    | :? BinaryExpressionSyntax as b -> b.IsKind SyntaxKind.CoalesceExpression || b.IsKind SyntaxKind.AddExpression || b.IsKind SyntaxKind.SubtractExpression
    | :? AssignmentExpressionSyntax as a -> not (is a.Left)
    | :? ConditionalExpressionSyntax as c -> not (is c.Condition)
    | :? StatementSyntax as s -> s :? ReturnStatementSyntax || s :? YieldStatementSyntax
    | _ -> true

/// May e be this or base, whatever it is cast to?
let rec private isInstance (e: ExpressionSyntax) =
    LargeStack.guard ()
    match e with
    | :? ThisExpressionSyntax
    | :? BaseExpressionSyntax -> true
    | :? ParenthesizedExpressionSyntax as p -> isInstance p.Expression
    | :? CastExpressionSyntax as c -> isInstance c.Expression
    | :? BinaryExpressionSyntax as b -> (b.IsKind SyntaxKind.AsExpression || b.IsKind SyntaxKind.CoalesceExpression) && isInstance b.Left || b.IsKind SyntaxKind.CoalesceExpression && isInstance b.Right
    | :? PostfixUnaryExpressionSyntax as p -> p.IsKind SyntaxKind.SuppressNullableWarningExpression && isInstance p.Operand
    | :? ConditionalExpressionSyntax as c -> isInstance c.WhenTrue || isInstance c.WhenFalse
    | :? SwitchExpressionSyntax as s -> s.Arms |> Seq.exists (fun a -> isInstance a.Expression)
    | _ -> false

/// Is e this, parentheses aside, whose members are those of the type around it?
let rec private isPlainThis (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> isPlainThis p.Expression
    | _ -> e :? ThisExpressionSyntax

/// Is n a name other code gives the member it stands for, never a local?
let private memberName (n: SyntaxNode) =
    match n.Parent with
    | :? MemberAccessExpressionSyntax as m -> obj.ReferenceEquals (m.Name, n)
    | :? MemberBindingExpressionSyntax
    | :? NameColonSyntax
    | :? NameEqualsSyntax
    | :? QualifiedNameSyntax -> true
    | _ -> false

let private wordToken (t: SyntaxToken) =
    let k = t.Kind ()
    k = SyntaxKind.IdentifierToken || SyntaxFacts.IsKeywordKind k || SyntaxFacts.IsContextualKeyword k
    || k = SyntaxKind.NumericLiteralToken || k = SyntaxKind.CharacterLiteralToken || stringKinds.Contains k

let private isLambda (n: SyntaxNode) = n :? AnonymousFunctionExpressionSyntax

/// Nodes the locals declared inside them end with.
let private scopes =
    set [ SyntaxKind.Block
          SyntaxKind.ForStatement
          SyntaxKind.ForEachStatement
          SyntaxKind.ForEachVariableStatement
          SyntaxKind.WhileStatement
          SyntaxKind.DoStatement
          SyntaxKind.UsingStatement
          SyntaxKind.LockStatement
          SyntaxKind.FixedStatement
          SyntaxKind.CatchClause
          SyntaxKind.SwitchSection
          SyntaxKind.SwitchExpressionArm
          SyntaxKind.QueryExpression ]

/// Could s move with the code after it that uses its locals? A constant can't
/// take a parameter, and a using ends where its block does.
let private movableDeclaration (s: StatementSyntax) =
    match s with
    | :? LocalDeclarationStatementSyntax as d ->
        not d.IsConst && d.UsingKeyword.IsKind SyntaxKind.None && not (d.Declaration.Type :? RefTypeSyntax)
    | _ -> not (unmovable.Contains (s.Kind ()))

/// Is child a statement embedded in n, which C# scopes as if in a block?
let private embedded (n: SyntaxNode) (child: SyntaxNode) =
    child :? StatementSyntax && not (n :? BlockSyntax) && (n :? StatementSyntax || n :? ElseClauseSyntax)

/// Do the locals declared under n end with it? A lambda's locals and
/// parameters can shadow those around it.
let private scope (n: SyntaxNode) =
    isLambda n || scopes.Contains (n.Kind ()) || (not (isNull n.Parent) && embedded n.Parent n)

/// A node's label as termOf makes it: its kind and the keywords it holds.
let private labelled (kind: SyntaxKind) (keywords: SyntaxKind list) =
    let words = keywords |> List.map SyntaxFacts.GetText
    Terms.label (String.concat " " (string kind :: words))

let private spelled (kind: SyntaxKind) = labelled kind []

let private rewrites =
    let node kind kids = Canonical.Node (spelled kind, kids)
    let nul = Canonical.Node (labelled SyntaxKind.NullLiteralExpression [ SyntaxKind.NullKeyword ], [])
    let isPattern pattern =
        Canonical.Node (labelled SyntaxKind.IsPatternExpression [ SyntaxKind.IsKeyword ], [ Canonical.Slot Canonical.Role.Operand; pattern ])
    let constantNull = node SyntaxKind.ConstantPattern [ nul ]
    Canonical.rewrites
        { Flipped =
            [ spelled SyntaxKind.GreaterThanExpression, spelled SyntaxKind.LessThanExpression
              spelled SyntaxKind.GreaterThanOrEqualExpression, spelled SyntaxKind.LessThanOrEqualExpression ]
          Negations = [ spelled SyntaxKind.EqualsExpression, spelled SyntaxKind.NotEqualsExpression ]
          Not = [ node SyntaxKind.LogicalNotExpression [ Canonical.Slot Canonical.Role.Operand ] ]
          Null = labelled SyntaxKind.NullLiteralExpression [ SyntaxKind.NullKeyword ]
          IsNull = { Comparison = spelled SyntaxKind.EqualsExpression; Spellings = [ isPattern constantNull ] }
          IsNotNull =
            { Comparison = spelled SyntaxKind.NotEqualsExpression
              Spellings = [ isPattern (Canonical.Node (labelled SyntaxKind.NotPattern [ SyntaxKind.NotKeyword ], [ constantNull ])) ] }
          Compound =
            Some
                { Assign = spelled SyntaxKind.SimpleAssignmentExpression
                  Operators =
                    [ SyntaxKind.AddExpression, SyntaxKind.AddAssignmentExpression
                      SyntaxKind.SubtractExpression, SyntaxKind.SubtractAssignmentExpression
                      SyntaxKind.MultiplyExpression, SyntaxKind.MultiplyAssignmentExpression
                      SyntaxKind.DivideExpression, SyntaxKind.DivideAssignmentExpression
                      SyntaxKind.ModuloExpression, SyntaxKind.ModuloAssignmentExpression
                      SyntaxKind.BitwiseAndExpression, SyntaxKind.AndAssignmentExpression
                      SyntaxKind.BitwiseOrExpression, SyntaxKind.OrAssignmentExpression
                      SyntaxKind.ExclusiveOrExpression, SyntaxKind.ExclusiveOrAssignmentExpression
                      SyntaxKind.LeftShiftExpression, SyntaxKind.LeftShiftAssignmentExpression
                      SyntaxKind.RightShiftExpression, SyntaxKind.RightShiftAssignmentExpression
                      SyntaxKind.UnsignedRightShiftExpression, SyntaxKind.UnsignedRightShiftAssignmentExpression
                      SyntaxKind.CoalesceExpression, SyntaxKind.CoalesceAssignmentExpression ]
                    |> List.map (fun (operator, compound) -> spelled operator, spelled compound)
                  Initializers = [ spelled SyntaxKind.ObjectInitializerExpression; spelled SyntaxKind.WithInitializerExpression ]
                  Plain =
                    [ SyntaxKind.IdentifierName
                      SyntaxKind.SimpleMemberAccessExpression
                      SyntaxKind.ElementAccessExpression
                      SyntaxKind.BracketedArgumentList
                      SyntaxKind.Argument
                      SyntaxKind.ThisExpression
                      SyntaxKind.BaseExpression
                      SyntaxKind.NumericLiteralExpression
                      SyntaxKind.StringLiteralExpression
                      SyntaxKind.CharacterLiteralExpression
                      SyntaxKind.TrueLiteralExpression
                      SyntaxKind.FalseLiteralExpression ]
                    |> List.map string }
          Ifs =
            [ Canonical.Node (
                  labelled SyntaxKind.IfStatement [ SyntaxKind.IfKeyword ],
                  [ Canonical.Slot Canonical.Role.Condition
                    Canonical.Slot Canonical.Role.Then
                    Canonical.Node (labelled SyntaxKind.ElseClause [ SyntaxKind.ElseKeyword ], [ Canonical.Slot Canonical.Role.Else ]) ]
              ) ]
          Complements = [ spelled SyntaxKind.NotEqualsExpression, spelled SyntaxKind.EqualsExpression ] }

/// A definition's body as a term: parentheses and this. seen through, locals
/// as locals, local functions left to their own units.
/// locals has the names declared in it, without an @. isLocal tells whether a
/// name is a local where it stands, and named what any other name stands for.
/// siblings has the names of the local functions a local function's body can
/// see, and is None for any other body.
let private termOf (locals: Set<string>) (siblings: Set<string> option) (isLocal: string -> SyntaxNode -> bool) (named: SyntaxNode -> string -> int -> Named) (bodies: SyntaxNode list) =
    let b = Terms.Builder ()
    let leaf text (t: SyntaxToken) flags =
        let node = b.Add (offsetSpan t.Span)
        b.Finish (node, Terms.label text, 0, flags)
    // names local functions use: the term leaves them out, so a local they
    // capture would look unused
    let captured =
        bodies
        |> Seq.collect _.DescendantNodes()
        |> Seq.filter (fun n -> n :? LocalFunctionStatementSyntax)
        |> Seq.collect _.DescendantTokens()
        |> Seq.filter (fun t -> t.IsKind SyntaxKind.IdentifierToken)
        |> Seq.map (fun t -> Terms.label (Terms.localText t.ValueText))
        |> Set.ofSeq
    // the binders, node and label, of the locals declared so far that the code
    // after the statement being built can use: a lambda's, a nested scope's
    // and an embedded statement's are dropped as each ends
    let leftBehind = System.Collections.Generic.List<struct (int * int)> ()
    // A local function has its own term. Keep its position as a barrier and
    // never offer an enclosing statement whose source would include its body.
    let mutable helpers = 0
    // how many nameofs the node being built is in: what they name, they don't touch
    let mutable naming = 0
    /// Tells what the code around root does to place, a local.
    let local (root: SyntaxNode) (place: Terms.Target) =
        match useOf root false with
        | Read -> ()
        | Rebind -> b.Tell (Access.Rebinds, place)
        | Mutate -> b.Tell (Access.Mutates, place)
    /// Tells what the code around root does to place, this or one of its
    /// members: assigning a bare member changes this.
    let instance (root: SyntaxNode) (place: Terms.Target) =
        if naming = 0 then
            b.Tell (Access.Reads, place)
            match useOf root false with
            | Read -> ()
            | Rebind ->
                b.Tell (Access.Mutates, Terms.Instance)
                b.Tell (Access.Mutates, place)
            | Mutate -> b.Tell (Access.Mutates, place)
    /// Tells that a method of this's, if root names one handed on, runs when
    /// whoever gets it calls it.
    let handedOn (root: SyntaxNode) =
        if naming = 0 && mayBeMethodGroup root then
            b.RunsLater ()
            b.Tell (Access.Mutates, Terms.Instance)
    let targetOf text meaning =
        match meaning with
        | Data
        | MaybeMethod -> Terms.Outside (Terms.label text)
        | OwnType -> Terms.Instance
        | OtherType full -> Terms.Outside (Terms.label full)
        | Namespace space -> Terms.Outside (Terms.label (space.ToDisplayString ()))
    /// Tells what the code around root, a name that is no local, does to what it names.
    let outside (root: SyntaxNode) (name: SimpleNameSyntax) =
        let text = name.Identifier.ValueText
        let meaning = named root text name.Arity
        instance root (targetOf text meaning)
        if meaning = MaybeMethod then handedOn root
    let parameters =
        bodies
        |> List.tryPick (fun body ->
            body.Ancestors () |> Seq.tryPick tryUnbox<LocalFunctionStatementSyntax>)
        |> Option.map (fun f -> f.ParameterList.Parameters |> Seq.map _.Identifier.ValueText |> Set.ofSeq)
        |> Option.defaultValue Set.empty
    let isSibling name = siblings |> Option.exists (Set.contains name)
    /// Tells what the code around i does to what it names, a local declared
    /// out of the body: a setter's value, an extension block's receiver or a
    /// local that this body, a local function's, captures.
    let declaredAround (i: IdentifierNameSyntax) =
        let name = i.Identifier.ValueText
        if siblings.IsSome then
            // other code reaches it as it does a field, and what it holds, as a
            // delegate, may change this: so it is part of this
            instance i (Terms.Outside (Terms.label name))
            if naming = 0 then b.Tell (Access.Reads, Terms.Instance)
            if isSibling name then handedOn i
        elif naming = 0 then
            let place = Terms.LocalNamed (Terms.label (Terms.localText name))
            b.Tell (Access.Reads, place)
            local i place
    /// Does e name the type around it, as A and Ns.A do in A?
    let isOwnType (e: ExpressionSyntax) =
        let rec first (e: ExpressionSyntax) =
            match e with
            | :? MemberAccessExpressionSyntax as m -> first m.Expression
            | :? AliasQualifiedNameSyntax as q -> q.Alias :> SimpleNameSyntax
            | :? SimpleNameSyntax as s -> s
            | _ -> null
        let means (at: SyntaxNode) (name: SimpleNameSyntax) = named at name.Identifier.ValueText name.Arity
        let start = first e
        not (isNull start) && not (locals.Contains start.Identifier.ValueText && isLocal start.Identifier.ValueText start) && means start start = OwnType
        && (match e with
            | :? MemberAccessExpressionSyntax as m -> means m m.Name <> Data
            | _ -> true)
    let rec build (at: SyntaxNode) (n: SyntaxNode) =
        LargeStack.guard ()
        let hole = if valuePosition at then TermFlags.Hole else TermFlags.None
        match n with
        | :? ParenthesizedExpressionSyntax as p -> build at p.Expression
        | :? MemberAccessExpressionSyntax as m when m.Expression.IsKind SyntaxKind.ThisExpression && (m.Name :? IdentifierNameSyntax) ->
            let node = b.Add (offsetSpan at.Span)
            let name = m.Name.Identifier.ValueText
            outside m m.Name
            b.Finish (node, Terms.label (Terms.labelOf (string SyntaxKind.IdentifierName) name), 0, hole)
        | :? IdentifierNameSyntax as i when locals.Contains i.Identifier.ValueText && not (memberName n) && not (SyntaxFacts.IsInNamespaceOrTypeContext i) ->
            let name = i.Identifier.ValueText
            let node = b.Add (offsetSpan i.Identifier.Span)
            if not (isLocal name i) then
                let meaning = named i name 0
                b.NamesMember (node, targetOf name meaning)
                if meaning = MaybeMethod then handedOn i
            else
                if siblings.IsSome && not (parameters.Contains name) then b.MayCapture (node, Terms.label name)
                if isSibling name then handedOn i
            b.Finish (node, Terms.label (Terms.localText name), 0, TermFlags.Local ||| hole)
            if naming = 0 then local n (Terms.LocalAt i.Identifier.SpanStart)
        | _ ->
            let declared = binderToken n
            let words = System.Text.StringBuilder (n.Kind().ToString ())
            let node = b.Add (offsetSpan at.Span)
            let mutable count = 0
            let helpersBefore = helpers
            let left = leftBehind.Count
            let kind = n.Kind ()
            // a write through a pointer reaches whatever its address is worked out from
            let conduct = if n.IsKind SyntaxKind.PointerIndirectionExpression && useOf n false <> Read then Unseen else conductOf n
            let names = conduct = Naming
            if names then naming <- naming + 1
            b.Conduct conduct
            if isLambda n || n :? QueryExpressionSyntax then b.RunsLater ()
            if kind = SyntaxKind.SwitchSection then b.SharesScope ()
            if checks n then b.Exit Exits.MayThrow
            if jumps.Contains kind then b.Exit Exits.Leaves
            match n with
            | :? ThrowStatementSyntax as t when isNull t.Expression -> b.Exit (Exits.Throws ||| Exits.Rethrows)
            | :? ThrowStatementSyntax
            | :? ThrowExpressionSyntax -> b.Exit Exits.Throws
            | :? InvocationExpressionSyntax as call ->
                // a method of this's or a delegate's may reach this
                if naming = 0 && not (onReceiver call) then b.Tell (Access.Mutates, Terms.Instance)
            | :? LabeledStatementSyntax -> b.Exit Exits.Entered
            | :? SimpleNameSyntax as i when not (memberName n) && not (SyntaxFacts.IsInNamespaceOrTypeContext i) && not (match i with :? IdentifierNameSyntax as name -> namesOther name | _ -> false) ->
                match i with
                | :? IdentifierNameSyntax as name when isLocal name.Identifier.ValueText name -> declaredAround name
                | _ -> outside n i
            | :? MemberAccessExpressionSyntax as m when mayBeMethodGroup m && (isInstance m.Expression || isOwnType m.Expression) ->
                // base's or an interface's member may be a method where the type around has data of its name
                if isInstance m.Expression && not (isPlainThis m.Expression) || named m m.Name.Identifier.ValueText m.Name.Arity <> Data then handedOn m
            | :? ThisExpressionSyntax
            | :? BaseExpressionSyntax -> instance n Terms.Instance
            | _ -> ()
            for c in n.ChildNodesAndTokens () do
                if c.IsNode then
                    let child = c.AsNode ()
                    if child :? LocalFunctionStatementSyntax then
                        helpers <- helpers + 1
                        let barrier = b.Add (offsetSpan child.Span)
                        // whoever calls it may run its writes to this and the locals it captures
                        b.RunsLater ()
                        b.Tell (Access.Mutates, Terms.Instance)
                        for name, t in child.DescendantTokens () |> Seq.filter (fun t -> t.IsKind SyntaxKind.IdentifierToken) |> Seq.map (fun t -> t.ValueText, t) |> Seq.distinctBy fst do
                            if locals.Contains name || isLocal name t.Parent then
                                let place = Terms.LocalNamed (Terms.label (Terms.localText name))
                                b.Tell (Access.Rebinds, place)
                                b.Tell (Access.Mutates, place)
                        b.Finish (barrier, Terms.label (string SyntaxKind.LocalFunctionStatement), 0, TermFlags.None)
                        count <- count + 1
                    else
                        let childLeft = leftBehind.Count
                        let first = b.Count
                        build child child
                        // a loop's, using's or lock's body is no operand of the code they run
                        if conduct = Unseen && (child :? StatementSyntax || child :? SwitchSectionSyntax) then b.OutOfReach first
                        count <- count + 1
                        if isLambda child || embedded n child then leftBehind.RemoveRange (childLeft, leftBehind.Count - childLeft)
                else
                    let t = c.AsToken ()
                    // whoever gets control meanwhile may call this
                    if t.IsKind SyntaxKind.AwaitKeyword || t.IsKind SyntaxKind.YieldKeyword then b.Tell (Access.Mutates, Terms.Instance)
                    match declared with
                    | Some d when t = d ->
                        let label = Terms.localText t.ValueText
                        leaf label t (TermFlags.Local ||| TermFlags.Binder)
                        if n :? VariableDeclaratorSyntax || n :? SingleVariableDesignationSyntax then
                            leftBehind.Add (struct (b.Count - 1, Terms.label label))
                        count <- count + 1
                    | _ ->
                        if wordToken t then words.Append(' ').Append (t.ValueText) |> ignore
            if names then naming <- naming - 1
            match n with
            | :? CatchClauseSyntax -> b.Contain Exits.Rethrows
            // a goto reaches no label in a block it is outside of
            | :? BlockSyntax
            | :? SwitchStatementSyntax -> b.Contain Exits.Entered
            | _ when isLambda n -> b.Contain (Exits.Leaves ||| Exits.Throws ||| Exits.Rethrows ||| Exits.MayThrow ||| Exits.Entered)
            | _ -> ()
            // a statement that leaves or rethrows can't go into a method of its own
            let stays = hasAny (Exits.Leaves ||| Exits.Rethrows) b.Exiting
            if scopes.Contains kind then leftBehind.RemoveRange (left, leftBehind.Count - left)
            let leaks = leftBehind.Count > left
            let containsHelper = helpers <> helpersBefore
            let root =
                match n with
                | _ when containsHelper -> false
                | :? ExpressionSyntax -> hole <> TermFlags.None && not leaks
                | :? StatementSyntax -> not (unmovable.Contains kind) && not stays && not leaks
                | _ -> false
            let flags =
                hole
                ||| (if root then TermFlags.Root else TermFlags.None)
                ||| (if wrappers.Contains kind then TermFlags.Wrapper else TermFlags.None)
                ||| (if kind = SyntaxKind.Block then TermFlags.Sequence else TermFlags.None)
                ||| (if scope n then TermFlags.Scope else TermFlags.None)
            b.Finish (node, Terms.label (string words), count, flags)
            match n with
            | :? StatementSyntax as s when leaks && not containsHelper && not stays && movableDeclaration s ->
                let binders = [ for k in left .. leftBehind.Count - 1 -> leftBehind[k] ]
                if binders |> List.forall (fun (struct (_, label)) -> not (captured.Contains label)) then
                    b.Mark (node, TermFlags.Declares)
                    for struct (i, _) in binders do b.Mark (i, TermFlags.Outlives)
            | _ -> ()
    let top = b.Add ValueNone
    for body in bodies do build body body
    b.Finish (top, Terms.label Terms.bodyText, bodies.Length, TermFlags.None)
    Canonical.apply rewrites b.Term


let private unitOf fieldsOf (isLocalIn: SyntaxNode -> string -> SyntaxNode -> bool) (resolved: Resolved) (declaredIn: Map<SourcePosition, Set<string>>) named siblings statics (marks: Set<string>) (n: SyntaxNode) : ParsedUnit =
    let helpers = n.DescendantNodes (fun d -> d = n || not (isHelper d)) |> Seq.filter isHelper |> List.ofSeq
    let helperSpans = helpers |> List.map _.FullSpan
    let ts = tokensOf helperSpans n
    let name, kind = nameAndKind n
    let attrs = attributes n
    let parameters = paramCount n
    let kind, test = RoslynTests.classify tests marks n attrs kind parameters (fun () -> declaredToken n |> Option.map _.ValueText |> Option.defaultValue name)
    let code =
        match n with
        | :? BaseMethodDeclarationSyntax as m -> [ m.ParameterList :> SyntaxNode; m.Body; m.ExpressionBody ]
        | :? LocalFunctionStatementSyntax as l -> [ l.ParameterList :> SyntaxNode; l.Body; l.ExpressionBody ]
        | :? PropertyDeclarationSyntax as p -> [ p.AccessorList :> SyntaxNode; p.ExpressionBody ]
        | :? IndexerDeclarationSyntax as i -> [ i.ParameterList :> SyntaxNode; i.AccessorList; i.ExpressionBody ]
        | :? BasePropertyDeclarationSyntax as p -> [ p.AccessorList :> SyntaxNode ]
        | _ -> [ n ]
        |> List.filter (isNull >> not)
        |> List.collect (tokensOf helperSpans)
    let ls = locals n
    let isLocal = isLocalIn n
    let owner, fields = fieldsOf n
    let readsData name id reach = resolved |> Resolved.about OwnData (startPosition id) (fun () -> guessData isLocal fields name id reach)
    let roles = fieldRolesOf isLocal readsData n
    let tokensOfKind kinds = textsOfKind kinds ts
    { Name = name
      Kind = kind
      Container = containerOf n
      FieldOwner = owner
      FieldReads = fieldReads roles
      FieldsDeclaredIn =
        if declaredIn.IsEmpty then Map.empty
        else
            n.DescendantNodes ()
            |> Seq.choose (function
                | :? IdentifierNameSyntax as id -> declaredIn.TryFind (startPosition id) |> Option.map (fun owners -> id.Identifier.ValueText, owners)
                | _ -> None)
            |> Seq.groupBy fst
            |> Seq.map (fun (name, all) -> name, all |> Seq.map snd |> Set.unionMany)
            |> Map.ofSeq
      Span = sourceSpan n
      Helpers = helpers |> List.map (fun h -> (sourceSpan h).Lines)
      Params = parameters
      Private = isPrivate n
      Pinned = pinned n name
      Fixture = isFixture SourceLanguage.CSharp kind name attrs
      Operators = tokensOfKind [ Keyword; Operator ]
      Operands = tokensOfKind [ Identifier; Literal; StringLiteral ]
      Decisions = decisions isHelper n
      Flow = flow isHelper n
      Lloc = lloc isHelper n
      Tokens = normalize ls code
      BodyTokens = bodyTokens structure ls (labels namesOther n) (nameUses (says statics) n) roles (bodyCode helperSpans n)
      Forwards = forwards n
      Spellings = Map.empty
      Term = Some (termOf (ls |> Set.map _.TrimStart('@')) (siblings n) isLocal named (bodyNodes n))
      References =
        let declared = declaredToken n |> Option.map token
        let own (t: Token) = declared |> Option.exists (fun d -> d.Line = t.Line && d.Column = t.Column)
        references ls (ts |> List.filter (own >> not))
      TestFacts = test }

// --- lint -----------------------------------------------------------------

let private hasComment (t: SyntaxToken) =
    Seq.append t.LeadingTrivia t.TrailingTrivia
    |> Seq.exists (fun tr -> tr.IsKind SyntaxKind.SingleLineCommentTrivia || tr.IsKind SyntaxKind.MultiLineCommentTrivia)

let rec private unparenthesized (e: ExpressionSyntax) =
    LargeStack.guard ()
    match e with
    | :? ParenthesizedExpressionSyntax as p -> unparenthesized p.Expression
    | _ -> e

let private isBoolLiteral (e: ExpressionSyntax) =
    e.IsKind SyntaxKind.TrueLiteralExpression || e.IsKind SyntaxKind.FalseLiteralExpression

let private isZero (e: ExpressionSyntax) = e.IsKind SyntaxKind.NumericLiteralExpression && e.ToString () = "0"

let private isCountCall (e: ExpressionSyntax) =
    match e with
    | :? InvocationExpressionSyntax as i ->
        i.ArgumentList.Arguments.Count = 0
        && (match i.Expression with
            | :? MemberAccessExpressionSyntax as m -> m.Name.Identifier.Text = "Count"
            | _ -> false)
    | _ -> false

let private inLoopBody (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.takeWhile (fun a -> not (a :? AnonymousFunctionExpressionSyntax || a :? LocalFunctionStatementSyntax || a :? MemberDeclarationSyntax))
    |> Seq.exists loop

/// Is e a string literal, or a + that adds one? Without types, conservatively
/// nothing else is taken for a string.
let rec private isStringValue (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> isStringValue p.Expression
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AddExpression -> isStringValue b.Left || isStringValue b.Right
    | _ -> e.IsKind SyntaxKind.StringLiteralExpression || e :? InterpolatedStringExpressionSyntax

let private isOne (e: ExpressionSyntax) = e.IsKind SyntaxKind.NumericLiteralExpression && e.ToString () = "1"

/// Does b compare a Count() call with none, as Any() would?
let private comparesCountWithNone (b: BinaryExpressionSyntax) =
    let count, other, flipped = if isCountCall b.Left then b.Left, b.Right, false else b.Right, b.Left, true
    isCountCall count
    && match b.Kind (), flipped with
       | (SyntaxKind.EqualsExpression | SyntaxKind.NotEqualsExpression), _
       | SyntaxKind.GreaterThanExpression, false
       | SyntaxKind.LessThanExpression, true -> isZero other
       | SyntaxKind.GreaterThanOrEqualExpression, false
       | SyntaxKind.LessThanOrEqualExpression, true -> isOne other
       | _ -> false

/// The catch clause n is in, unless a lambda or local function comes between.
let private enclosingCatch (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.takeWhile (fun a -> not (a :? AnonymousFunctionExpressionSyntax || a :? LocalFunctionStatementSyntax || a :? MemberDeclarationSyntax))
    |> Seq.tryPick (function :? CatchClauseSyntax as c -> Some c | _ -> None)

/// Does e hand on the variable name whole: as itself, cast or parenthesised, as
/// an argument of a call or creation, an element of a collection, a branch of a
/// ?: or ??, or an initializer's value? Its members (name.Message) don't count.
let rec private passesWhole name (e: ExpressionSyntax) =
    let any (es: ExpressionSyntax seq) = es |> Seq.exists (passesWhole name)
    let args (a: BaseArgumentListSyntax) = not (isNull a) && any (a.Arguments |> Seq.map _.Expression)
    let elements (i: InitializerExpressionSyntax) = not (isNull i) && any i.Expressions
    match e with
    | :? IdentifierNameSyntax as i -> i.Identifier.Text = name
    | :? ParenthesizedExpressionSyntax as p -> passesWhole name p.Expression
    | :? CastExpressionSyntax as c -> passesWhole name c.Expression
    | :? PostfixUnaryExpressionSyntax as p when p.IsKind SyntaxKind.SuppressNullableWarningExpression -> passesWhole name p.Operand
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AsExpression -> passesWhole name b.Left
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.CoalesceExpression -> any [ b.Left; b.Right ]
    | :? ConditionalExpressionSyntax as c -> any [ c.WhenTrue; c.WhenFalse ]
    | :? InvocationExpressionSyntax as i -> args i.ArgumentList
    | :? BaseObjectCreationExpressionSyntax as o -> args o.ArgumentList || elements o.Initializer
    | :? ArrayCreationExpressionSyntax as a -> elements a.Initializer
    | :? ImplicitArrayCreationExpressionSyntax as a -> elements a.Initializer
    | :? InitializerExpressionSyntax as i -> elements i
    | :? CollectionExpressionSyntax as c -> c.Elements |> Seq.exists (function :? ExpressionElementSyntax as x -> passesWhole name x.Expression | _ -> false)
    | :? AssignmentExpressionSyntax as a -> passesWhole name a.Right
    | _ -> false

/// Does the throw at n make a new exception in a catch without handing it the
/// caught one whole? A catch that names none can't hand it on either.
let private dropsCaught (n: SyntaxNode) (thrown: ExpressionSyntax) =
    match thrown, enclosingCatch n with
    | (:? BaseObjectCreationExpressionSyntax as e), Some c ->
        Option.ofObj c.Declaration |> Option.map _.Identifier.Text |> Option.filter ((<>) "")
        |> Option.forall (fun name -> not (passesWhole name e))
    | _ -> false

/// The condition n tests: if, while, do, a ternary, a when clause or catch filter.
let private conditionOf (n: SyntaxNode) : SyntaxNode option =
    match n with
    | :? IfStatementSyntax as s -> Some s.Condition
    | :? WhileStatementSyntax as s -> Some s.Condition
    | :? DoStatementSyntax as s -> Some s.Condition
    | :? ConditionalExpressionSyntax as e -> Some e.Condition
    | :? WhenClauseSyntax as w -> Some w.Condition
    | :? CatchFilterClauseSyntax as f -> Some f.FilterExpression
    | _ -> None

/// The && and || in a condition, those in its lambdas left out.
let private logicalCount (c: SyntaxNode) =
    c.DescendantNodesAndSelf (fun d -> not (d :? AnonymousFunctionExpressionSyntax))
    |> Seq.filter (fun d -> d.IsKind SyntaxKind.LogicalAndExpression || d.IsKind SyntaxKind.LogicalOrExpression)
    |> Seq.length

let private keywords =
    set [ "var"; "new"; "return"; "in"; "int"; "string"; "bool"; "void"; "null"; "true"; "false"; "this"; "await"; "throw"
          "typeof"; "nameof"; "out"; "ref"; "foreach"; "else"; "case"; "break"; "continue"; "yield"; "static"; "readonly"
          "const"; "public"; "private"; "object"; "long"; "double"; "char"; "byte" ]

let private codeLine =
    System.Text.RegularExpressions.Regex (@"^(?:[{}].*|.*[{}]|.*[(=\[.].*;|(?:return|break|continue|throw|yield|goto)\b.*;|[A-Za-z_@][\w.<>]*\s*\(.*\)|(?:if|while|for|foreach|switch|using|lock|catch)\s*\(.*\)|else|try|do)$")

let private looksLikeCode = Lint.looksLikeCode codeLine keywords

/// The // comments alone on their lines (position, text after the slashes).
let private lineComments (root: SyntaxNode) =
    let source = root.SyntaxTree.GetText ()
    root.DescendantTrivia ()
    |> Seq.filter (fun t -> t.IsKind SyntaxKind.SingleLineCommentTrivia)
    |> Seq.choose (fun t ->
        let p = root.SyntaxTree.GetLineSpan(t.Span).StartLinePosition
        let before = source.Lines[p.Line].ToString().Substring (0, p.Character)
        if System.String.IsNullOrWhiteSpace before then Some (Roslyn.position p, t.ToString().TrimStart '/') else None)

let private primitiveParameter (p: ParameterSyntax) =
    match p.Type with
    | :? PredefinedTypeSyntax as t when not (t.Keyword.IsKind SyntaxKind.ObjectKeyword) -> Some (t.Keyword.Kind ())
    | _ -> None

let private evidence (n: SyntaxNode) =
    let candidate =
        match n with
        | :? ReturnStatementSyntax as r -> Option.ofObj r.Expression
        | :? ArrowExpressionClauseSyntax as a -> Some a.Expression
        | :? ForStatementSyntax as f -> Option.ofObj f.Condition
        | _ -> conditionOf n |> Option.bind (function :? ExpressionSyntax as e -> Some e | _ -> None)
    match candidate |> Option.map unparenthesized with
    | Some e when e.IsKind SyntaxKind.LogicalAndExpression || e.IsKind SyntaxKind.LogicalOrExpression ->
        let spelling (t: SyntaxToken) = t.Text
        Lint.predicate (sourceSpan e).Start (e.DescendantTokens () |> Seq.map spelling)
    | _ -> None

let private literal (e: ExpressionSyntax) =
    match unparenthesized e with
    | :? LiteralExpressionSyntax as l -> literalValue l.Token
    | :? PrefixUnaryExpressionSyntax as u ->
        match u.Kind (), unparenthesized u.Operand with
        // Only a direct, unsuffixed operand gets C#'s Int32.MinValue exception.
        | SyntaxKind.UnaryMinusExpression, (:? LiteralExpressionSyntax as l)
            when u.Operand.IsKind SyntaxKind.NumericLiteralExpression && l.Token.Value = box 2147483648u
                 && not (l.Token.Text.EndsWith("U", System.StringComparison.OrdinalIgnoreCase)) ->
            Some (LiteralValue.Integer System.Int32.MinValue)
        | SyntaxKind.UnaryMinusExpression, (:? LiteralExpressionSyntax as l) -> signedInteger UnaryMinus l.Token
        | SyntaxKind.UnaryPlusExpression, (:? LiteralExpressionSyntax as l) -> signedInteger UnaryPlus l.Token
        | _ -> None
    | _ -> None

let private namePath expression =
    let rec path names e =
        LargeStack.guard ()
        match unparenthesized e with
        | :? InstanceExpressionSyntax as root -> Some (Lint.instanceRoot (root.ToString ()) :: names)
        | :? IdentifierNameSyntax as id -> Some (id.Identifier.ValueText :: names)
        | :? MemberAccessExpressionSyntax as m when m.IsKind SyntaxKind.SimpleMemberAccessExpression && not (isNull m.Expression) ->
            path (m.Name.Identifier.ValueText :: names) m.Expression
        | _ -> None
    path [] expression

let private boundaryOperand expression =
    match literal expression with
    | Some (LiteralValue.Integer n) -> Some (BoundaryOperand.Number n)
    | _ -> namePath expression |> Option.map BoundaryOperand.Path

let private caseLabel expression =
    match literal expression with
    | Some (LiteralValue.Text text) -> Some (CaseLabel.Text text)
    | _ -> namePath expression |> Option.map CaseLabel.Name

let private boundary (b: BinaryExpressionSyntax) =
    let compare = Lint.boundary SourceLanguage.CSharp boundaryOperand
    match b.Kind () with
    | SyntaxKind.LessThanExpression -> compare Strict b.Left b.Right
    | SyntaxKind.LessThanOrEqualExpression -> compare Inclusive b.Left b.Right
    | SyntaxKind.GreaterThanExpression -> compare Strict b.Right b.Left
    | SyntaxKind.GreaterThanOrEqualExpression -> compare Inclusive b.Right b.Left
    | _ -> None

let private classify (e: ExpressionSyntax) =
    let name (e: ExpressionSyntax) =
        match unparenthesized e with
        | :? IdentifierNameSyntax as id -> Some (id.Identifier.ValueText)
        | _ -> None
    match e with
    | :? BinaryExpressionSyntax as b ->
        let chain kind = Lint.Chain (kind, unparenthesized b.Left, unparenthesized b.Right)
        let compare kind = Lint.comparison kind name literal b.Left b.Right
        match b.Kind () with
        | SyntaxKind.LogicalOrExpression -> chain Lint.Include
        | SyntaxKind.LogicalAndExpression -> chain Lint.Exclude
        | SyntaxKind.EqualsExpression -> compare Lint.Include
        | SyntaxKind.NotEqualsExpression -> compare Lint.Exclude
        | _ -> Lint.Other
    | _ -> Lint.Other

let private patternLabels (pattern: PatternSyntax) =
    let pending = System.Collections.Generic.Stack<PatternSyntax> ()
    pending.Push pattern
    seq {
        while pending.Count > 0 do
            match pending.Pop () with
            | :? ParenthesizedPatternSyntax as p -> pending.Push p.Pattern
            | :? BinaryPatternSyntax as p when p.IsKind SyntaxKind.OrPattern ->
                pending.Push p.Left
                pending.Push p.Right
            | :? ConstantPatternSyntax as c -> yield caseLabel c.Expression
            | :? DiscardPatternSyntax -> ()
            | _ -> yield None
    }

let private observations units (nodes: SyntaxNode list) =
    let memberAt = Lint.flagMember units
    let field (operand: ExpressionSyntax) =
        match operand with
        | :? IdentifierNameSyntax as id -> memberAt (sourceSpan id).Start id.Identifier.ValueText None
        | :? MemberAccessExpressionSyntax as m when m.IsKind SyntaxKind.SimpleMemberAccessExpression && not (isNull m.Expression) ->
            memberAt (sourceSpan m.Name).Start m.Name.Identifier.ValueText (namePath m.Expression)
        | _ -> None
    let operand expression =
        match unparenthesized expression with
        | :? PrefixUnaryExpressionSyntax as u when u.IsKind SyntaxKind.LogicalNotExpression -> unparenthesized u.Operand
        | e -> e
    let flag expression = field (operand expression)
    let missing e = (unparenthesized e).IsKind SyntaxKind.NullLiteralExpression
    let presence expression =
        match operand expression with
        | :? MemberAccessExpressionSyntax as m when m.Name.Identifier.ValueText = "HasValue" && not (isNull m.Expression) ->
            field (unparenthesized m.Expression)
        | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.EqualsExpression || b.IsKind SyntaxKind.NotEqualsExpression ->
            if missing b.Left then field (unparenthesized b.Right)
            elif missing b.Right then field (unparenthesized b.Left)
            else None
        | :? IsPatternExpressionSyntax as p ->
            let pattern =
                match p.Pattern with
                | :? UnaryPatternSyntax as u when u.IsKind SyntaxKind.NotPattern -> u.Pattern
                | other -> other
            match pattern with
            | :? ConstantPatternSyntax as c when missing c.Expression -> field (unparenthesized p.Expression)
            | _ -> None
        | _ -> None
    let observe = Lint.classifications classify (fun e -> (sourceSpan e).Start)
    [ for n in nodes do
          yield! evidence n |> Option.toList
          match n with
          | :? MemberAccessExpressionSyntax as m when m.IsKind SyntaxKind.SimpleMemberAccessExpression && not (isNull m.Expression) ->
              let target = includingParentheses<ParenthesizedExpressionSyntax> m
              match target.Parent with
              | :? InvocationExpressionSyntax as call when obj.ReferenceEquals (call.Expression, target) -> ()
              | _ ->
                  let receiver () =
                      if useOf m false = Read && not (m.Ancestors () |> Seq.exists isNameofCall) then namePath m.Expression
                      else None
                  match Lint.storedClassification m.Name.Identifier.ValueText receiver with
                  | Some fact -> yield (sourceSpan m).Start, fact
                  | None -> ()
          | :? InvocationExpressionSyntax as call when not (isNull call.ArgumentList) && call.ArgumentList.Arguments.Count = 1 ->
              let callee =
                  match call.Expression with
                  | :? IdentifierNameSyntax as id -> Some id.Identifier.ValueText
                  | :? MemberAccessExpressionSyntax as m -> Some m.Name.Identifier.ValueText
                  | _ -> None
              let argument () =
                  namePath call.ArgumentList.Arguments[0].Expression
              match callee |> Option.bind (fun name -> Lint.classifierCall name argument) with
              | Some fact -> yield (sourceSpan call).Start, fact
              | None -> ()
          | :? InitializerExpressionSyntax as c when c.IsKind SyntaxKind.ObjectInitializerExpression ->
              let typeName =
                  match c.Parent with
                  | :? ObjectCreationExpressionSyntax as o -> Some (o.Type.ToString ())
                  | _ -> None
              let optional (e: ExpressionSyntax) =
                  match e with
                  | :? AssignmentExpressionSyntax as a when missing a.Right ->
                      match a.Left with
                      | :? IdentifierNameSyntax as id -> Some id.Identifier.ValueText
                      | _ -> None
                  | _ -> None
              yield! Lint.initializedPairs (sourceSpan c).Start typeName (Seq.choose optional c.Expressions)
          | :? SwitchExpressionSyntax as s ->
              let labels = s.Arms |> Seq.collect (fun arm -> patternLabels arm.Pattern)
              yield! Lint.discriminator (sourceSpan s).Start labels |> Option.toList
          | :? SwitchStatementSyntax as s ->
              let labels =
                  seq {
                      for section in s.Sections do
                          for label in section.Labels do
                              match label with
                              | :? CaseSwitchLabelSyntax as c -> yield caseLabel c.Value
                              | :? CasePatternSwitchLabelSyntax as c -> yield! patternLabels c.Pattern
                              | :? DefaultSwitchLabelSyntax -> ()
                              | _ -> yield None
                  }
              yield! Lint.discriminator (sourceSpan s).Start labels |> Option.toList
          | :? InitializerExpressionSyntax as c when c.IsKind SyntaxKind.ArrayInitializerExpression || c.IsKind SyntaxKind.CollectionInitializerExpression ->
              yield! Lint.collection (sourceSpan c).Start (Seq.map literal c.Expressions) |> Option.toList
          | :? CollectionExpressionSyntax as c ->
              let item (element: CollectionElementSyntax) =
                  match element with
                  | :? ExpressionElementSyntax as x -> literal x.Expression
                  | _ -> None
              yield! Lint.collection (sourceSpan c).Start (Seq.map item c.Elements) |> Option.toList
          | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.CoalesceExpression ->
              let fallback = unparenthesized b.Right
              yield! Lint.sentinel (sourceSpan fallback).Start (namePath b.Left) (literal fallback) |> Option.toList
          | :? BinaryExpressionSyntax as b ->
              yield! observe b
              if b.IsKind SyntaxKind.LogicalAndExpression || b.IsKind SyntaxKind.LogicalOrExpression then
                  yield! Lint.presencePair (sourceSpan b).Start presence b.Left b.Right |> Option.toList
                  yield! Lint.booleanPair (sourceSpan b).Start flag b.Left b.Right |> Option.toList
              match boundary b with
              | Some fact -> yield (sourceSpan b).Start, fact
              | None -> ()
          | _ -> () ]

let private lints path (root: SyntaxNode) =
    let at = findingAt path
    [ for n in root.DescendantNodes () do
          match conditionOf n |> Option.map (fun c -> c, logicalCount c) with
          | Some (c, count) when count >= Lint.conditionLimit -> yield Lint.complexCondition path (startPosition c) count
          | _ -> ()
          match n with
          | :? BaseParameterListSyntax as ps when ps.Parameters.Count >= 3 ->
              yield! Lint.interchangeable path primitiveParameter (fun p -> (sourceSpan p).Start) ps.Parameters
          | :? ArgumentSyntax as a when isNull a.NameColon && (a.Parent :? ArgumentListSyntax) ->
              let arg = unparenthesized a.Expression
              if isBoolLiteral arg then yield at LintRule.PositionalBoolean (arg :> SyntaxNode)
          | :? CatchClauseSyntax as c when not (isNull c.Block) && c.Block.Statements.Count = 0 && not (hasComment c.Block.CloseBraceToken) && not (hasComment c.Block.OpenBraceToken) ->
              yield at LintRule.EmptyCatch n
          | :? ThrowStatementSyntax as t when (t.Expression :? IdentifierNameSyntax) ->
              let name = (t.Expression :?> IdentifierNameSyntax).Identifier.Text
              let caught =
                  n.Ancestors () |> Seq.tryPick (function :? CatchClauseSyntax as c -> Some c | _ -> None)
                  |> Option.bind (fun c -> Option.ofObj c.Declaration) |> Option.map _.Identifier.Text
              if caught = Some name then yield at LintRule.RethrowCaught n
          | :? ThrowStatementSyntax as t when dropsCaught n t.Expression -> yield at LintRule.ThrowWithoutInner n
          | :? ThrowExpressionSyntax as t when dropsCaught n t.Expression -> yield at LintRule.ThrowWithoutInner n
          | :? MethodDeclarationSyntax as m ->
              if m.Modifiers |> Seq.exists (fun t -> t.Text = "async") && m.ReturnType.ToString () = "void" then
                  let ps = m.ParameterList.Parameters
                  let handler = ps.Count = 2 && not (isNull ps[1].Type) && ps[1].Type.ToString().EndsWith "EventArgs"
                  if not handler then yield at LintRule.AsyncVoid n
              if m.Modifiers |> Seq.exists (fun t -> t.Text = "public") then
                  let documented =
                      m.GetLeadingTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.SingleLineDocumentationCommentTrivia || t.IsKind SyntaxKind.MultiLineDocumentationCommentTrivia)
                  if not documented then yield at LintRule.MissingDocstring n
          | :? InvocationExpressionSyntax as i ->
              let callee = i.Expression.ToString ()
              if callee = "GC.Collect" || callee = "System.GC.Collect" then yield at LintRule.GcCollect n
              match i.Expression with
              | :? MemberAccessExpressionSyntax as m when i.ArgumentList.Arguments.Count = 0 ->
                  let blocking =
                      m.Name.Identifier.Text = "Wait"
                      || m.Name.Identifier.Text = "GetResult" && m.Expression.ToString().EndsWith "GetAwaiter()"
                  if blocking then yield at LintRule.BlockingWait n
              | _ -> ()
          | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.EqualsExpression || b.IsKind SyntaxKind.NotEqualsExpression ->
              if isBoolLiteral b.Left || isBoolLiteral b.Right then yield at LintRule.BoolLiteralComparison n
              if comparesCountWithNone b then yield at LintRule.CountForAny n
          | :? BinaryExpressionSyntax as b when comparesCountWithNone b -> yield at LintRule.CountForAny n
          | :? AssignmentExpressionSyntax as a when a.IsKind SyntaxKind.AddAssignmentExpression && inLoopBody n && isStringValue a.Right ->
              yield at LintRule.StringConcatInLoop n
          | _ -> () ]
    @ Lint.commentedOutCode path looksLikeCode (lineComments root)

// --- the file -------------------------------------------------------------

let private commentKinds =
    set [ SyntaxKind.SingleLineCommentTrivia
          SyntaxKind.MultiLineCommentTrivia
          SyntaxKind.SingleLineDocumentationCommentTrivia
          SyntaxKind.MultiLineDocumentationCommentTrivia
          SyntaxKind.DisabledTextTrivia ]

/// The file at path; marks are the attributes that make a method a test, and
/// resolved what a type check settled.
let parse (marks: Set<string>) (resolved: Resolved) (path: string) (source: string) : ParsedFile =
    // Index owners once per file. With none, skip the owner walk for every unit.
    let declaredIn =
        resolved
        |> Map.toSeq
        |> Seq.choose (fun (at, answer) -> answer.DeclaringTypes |> Option.map (fun owners -> at, owners))
        |> Map.ofSeq
    let tree = CSharpSyntaxTree.ParseText (source, parseOptions, path)
    let root = tree.GetRoot ()
    let allTokens = root.DescendantTokens () |> Seq.filter (fun t -> not (t.IsKind SyntaxKind.EndOfFileToken)) |> List.ofSeq
    let trivia = root.DescendantTrivia (fun _ -> true) |> Seq.filter (fun t -> commentKinds.Contains (t.Kind ())) |> List.ofSeq
    let codeLines = allTokens |> Seq.collect (fun t -> spanLines tree t.Span)
    let commentLines = trivia |> Seq.collect (fun t -> spanLines tree t.Span)
    let classes = lineClasses (lineCount source) codeLines commentLines
    let extents =
        root.DescendantNodes ()
        |> Seq.filter (fun n -> n :? MemberDeclarationSyntax || n :? StatementSyntax)
        |> Seq.map (fun n -> (sourceSpan n).Lines)
        |> List.ofSeq
    let comments =
        trivia
        |> Seq.filter (fun t -> t.IsKind SyntaxKind.SingleLineCommentTrivia || t.IsKind SyntaxKind.MultiLineCommentTrivia)
        |> Seq.map (fun t ->
            let p = tree.GetLineSpan t.Span
            Roslyn.position p.StartLinePosition, t.ToString ())
    let nodes = root.DescendantNodes () |> List.ofSeq
    let fileTokens = allTokens |> List.map token
    let model = lazy (CSharpCompilation.Create("File", [ tree ]).GetSemanticModel (tree, false))
    let units = nodes |> List.filter isUnitNode |> List.map (unitOf (fieldsByType isType ownerOf fields nodes) (isLocalAt model) resolved declaredIn (namedIn model) (siblingsIn ()) (staticsOf nodes) marks)
    { Namespaces = nodes |> List.choose (function :? BaseNamespaceDeclarationSyntax as ns -> Some (ns.Name.ToString ()) | _ -> None) |> List.distinct
      Imports =
        nodes
        |> List.choose (function
            | :? UsingDirectiveSyntax as u when not (isNull u.NamespaceOrType) -> Some (u.NamespaceOrType.ToString ())
            | _ -> None)
        |> List.distinct
      Declares =
        nodes
        |> List.choose (function
            | :? BaseTypeDeclarationSyntax as t -> Some t.Identifier.Text
            | :? DelegateDeclarationSyntax as d -> Some d.Identifier.Text
            | _ -> None)
        |> List.distinct
      Mentions = mentions fileTokens
      TopDecisions = decisions isUnitNode root
      TopFlow = flow isUnitNode root
      Units = units
      Values = []
      Tokens = normalize (locals root) fileTokens
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Evidence = observations units nodes
      Lints = lints path root }

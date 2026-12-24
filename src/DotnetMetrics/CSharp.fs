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
    let span = t.SyntaxTree.GetLineSpan t.Span
    { Kind = tokenKind t
      Text = t.Text
      Line = span.StartLinePosition.Line + 1
      Column = span.StartLinePosition.Character + 1 }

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
    | :? QueryContinuationSyntax as q -> Some q.Identifier.Text
    | _ -> None

let private locals (n: SyntaxNode) =
    n.DescendantNodesAndSelf () |> Seq.choose declaredName |> Seq.filter ((<>) "") |> Set.ofSeq

/// A name without the @ that code may write before any: only a keyword needs it.
let private unescaped (name: string) =
    let bare = name.TrimStart '@'
    if SyntaxFacts.GetKeywordKind bare = SyntaxKind.None then bare else name

/// Does id, a field's name, name a member of an anonymous object too, as in
/// new { Price } and new { this.Price }?
let private namesMember (locals: Set<string>) (id: IdentifierNameSyntax) =
    let read: SyntaxNode =
        match id.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Name, id) -> m
        | _ -> id
    match read.Parent with
    | :? AnonymousObjectMemberDeclaratorSyntax as d -> isNull d.NameEquals && not (obj.ReferenceEquals (read, id) && locals.Contains id.Identifier.Text)
    | _ -> false

/// An identifier naming a parameter, a member of a new object or a type.
let private namesOther (id: IdentifierNameSyntax) =
    match id.Parent with
    | :? NameColonSyntax
    | :? NameEqualsSyntax -> true
    | :? AssignmentExpressionSyntax as a -> obj.ReferenceEquals (a.Left, id) && a.Parent :? InitializerExpressionSyntax
    | _ -> SyntaxFacts.IsInTypeOnlyContext id

let private typeKey (t: TypeDeclarationSyntax) = $"{t.Identifier.Text}`{t.Arity}"

let private ownerOf (t: TypeDeclarationSyntax) =
    t
    |> pathOf (function
        | :? BaseNamespaceDeclarationSyntax as n -> Some (n.Name.ToString ())
        | :? TypeDeclarationSyntax as t -> Some (typeKey t)
        | _ -> None)

let private fields (declared: TypeDeclarationSyntax) =
    seq {
        for t in parts typeKey declared do
            if not (isNull t.ParameterList) then
                for p in t.ParameterList.Parameters do yield p.Identifier.Text
            for memberNode in t.Members do
                match memberNode with
                | :? FieldDeclarationSyntax as f ->
                    for v in f.Declaration.Variables do yield v.Identifier.Text
                | :? PropertyDeclarationSyntax as p -> yield p.Identifier.Text
                | _ -> ()
    }
    |> Seq.map unescaped
    |> Set.ofSeq
    |> fun names -> { Owner = ownerOf declared; Bare = names; Qualified = names; Selves = set [ "this" ] }

/// Names that read as calls but are worked out by the compiler.
let private compileTime = set [ "nameof" ]

/// Names in a type position that name no type of their own.
let private contextualTypes = set [ "var"; "dynamic"; "nint"; "nuint"; "unmanaged"; "notnull" ]

/// The static members of each type the file declares, enum members
/// included, by type name.
let private staticsOf (nodes: SyntaxNode seq) =
    let statics = Dictionary<string, HashSet<string>> ()
    let add (t: BaseTypeDeclarationSyntax) (names: string seq) =
        let key = t.Identifier.ValueText
        if not (statics.ContainsKey key) then statics[key] <- HashSet<string> ()
        statics[key].UnionWith names
    let isStatic (m: MemberDeclarationSyntax) =
        m.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.StaticKeyword || t.IsKind SyntaxKind.ConstKeyword)
    for n in nodes do
        match n with
        | :? EnumDeclarationSyntax as e -> add e (e.Members |> Seq.map _.Identifier.ValueText)
        | :? TypeDeclarationSyntax as t ->
            add t [ for m in t.Members do
                        if isStatic m then
                            match m with
                            | :? MethodDeclarationSyntax as m -> yield m.Identifier.ValueText
                            | :? PropertyDeclarationSyntax as p -> yield p.Identifier.ValueText
                            | :? BaseFieldDeclarationSyntax as f -> for v in f.Declaration.Variables -> v.Identifier.ValueText
                            | _ -> () ]
        | _ -> ()
    statics

/// What a name under n says, other than a value: a label, the method an
/// invocation names, or a type. A namespace or containing type before a type
/// is a label, and so is the receiver of a member that a type of the file
/// declares static under that receiver's name: `Color.FromName(s)` reaches
/// the type even where a property is named Color too.
let private says (statics: Dictionary<string, HashSet<string>>) (locals: Set<string>) (mark: SyntaxToken -> NameUse -> unit) (n: SyntaxNode) =
    match n with
    | :? SimpleNameSyntax as name when SyntaxFacts.IsInTypeOnlyContext name ->
        match name.Parent with
        | :? QualifiedNameSyntax as q when obj.ReferenceEquals (q.Left, name) -> mark name.Identifier NameUse.Label
        | _ when contextualTypes.Contains name.Identifier.ValueText -> mark name.Identifier NameUse.Label
        | _ -> mark name.Identifier NameUse.TypeName
    | :? IdentifierNameSyntax as id when namesOther id || namesMember locals id -> mark id.Identifier NameUse.Label
    | :? InvocationExpressionSyntax as call ->
        match call.Expression with
        | :? SimpleNameSyntax as s when not (compileTime.Contains s.Identifier.ValueText) -> mark s.Identifier NameUse.Call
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
    | :? MethodDeclarationSyntax as m -> m.Identifier.Text, "method"
    | :? ConstructorDeclarationSyntax as c -> c.Identifier.Text, "constructor"
    | :? DestructorDeclarationSyntax as d -> "~" + d.Identifier.Text, "finalizer"
    | :? OperatorDeclarationSyntax as o -> "operator " + o.OperatorToken.Text, "operator"
    | :? ConversionOperatorDeclarationSyntax as c -> "operator " + c.Type.ToString (), "operator"
    | :? LocalFunctionStatementSyntax as l -> l.Identifier.Text, "local-function"
    | :? PropertyDeclarationSyntax as p -> p.Identifier.Text, "property"
    | :? IndexerDeclarationSyntax -> "this[]", "indexer"
    | :? EventDeclarationSyntax as e -> e.Identifier.Text, "event"
    | _ -> n.Kind().ToString (), "member"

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
    { Language = "cs"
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

/// The body's tokens, a name spelled one way whether escaped or not.
let private bodyCode (helperSpans: Text.TextSpan list) (n: SyntaxNode) =
    let body = bodySpans n
    n.DescendantTokens ()
    |> Seq.filter (fun t -> not t.IsMissing && body |> List.exists (fun s -> s.Contains t.Span))
    |> Seq.filter (fun t -> helperSpans |> List.forall (fun s -> not (s.Contains t.Span)))
    |> Seq.map (token >> fun t -> if t.Kind = Identifier then { t with Text = unescaped t.Text } else t)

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
let private termOf (locals: Set<string>) (bodies: SyntaxNode list) =
    let b = Terms.Builder ()
    let leaf text (t: SyntaxToken) flags =
        let node = b.Add (t.SpanStart, t.Span.Length)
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
    // bare throws with no catch of their own in the statement being built
    let mutable rethrows = 0
    // A local function has its own term. Keep its position as a barrier and
    // never offer an enclosing statement whose source would include its body.
    let mutable helpers = 0
    // returns whether the subtree holds a jump, lambdas aside
    let rec build (at: SyntaxNode) (n: SyntaxNode) : bool =
        LargeStack.guard ()
        let hole = if valuePosition at then TermFlags.Hole else TermFlags.None
        match n with
        | :? ParenthesizedExpressionSyntax as p -> build at p.Expression
        | :? MemberAccessExpressionSyntax as m when m.Expression.IsKind SyntaxKind.ThisExpression && (m.Name :? IdentifierNameSyntax) ->
            let node = b.Add (at.SpanStart, at.Span.Length)
            b.Finish (node, Terms.label (Terms.labelOf (string SyntaxKind.IdentifierName) m.Name.Identifier.ValueText), 0, hole)
            false
        | :? IdentifierNameSyntax as i when locals.Contains i.Identifier.ValueText && not (memberName n) && not (SyntaxFacts.IsInNamespaceOrTypeContext i) ->
            leaf (Terms.localText i.Identifier.ValueText) i.Identifier (TermFlags.Local ||| hole)
            false
        | _ ->
            let declared = binderToken n
            let words = System.Text.StringBuilder (n.Kind().ToString ())
            let node = b.Add (at.SpanStart, at.Span.Length)
            let mutable count = 0
            let before = rethrows
            let helpersBefore = helpers
            let left = leftBehind.Count
            let mutable jump = jumps.Contains (n.Kind ())
            for c in n.ChildNodesAndTokens () do
                if c.IsNode then
                    let child = c.AsNode ()
                    if child :? LocalFunctionStatementSyntax then
                        helpers <- helpers + 1
                        let barrier = b.Add (child.SpanStart, child.Span.Length)
                        b.Finish (barrier, Terms.label (string SyntaxKind.LocalFunctionStatement), 0, TermFlags.None)
                        count <- count + 1
                    else
                        let childLeft = leftBehind.Count
                        let j = build child child
                        count <- count + 1
                        if isLambda child || embedded n child then leftBehind.RemoveRange (childLeft, leftBehind.Count - childLeft)
                        if not (isLambda child) then jump <- jump || j
                else
                    let t = c.AsToken ()
                    match declared with
                    | Some d when t = d ->
                        let label = Terms.localText t.ValueText
                        leaf label t (TermFlags.Local ||| TermFlags.Binder)
                        if n :? VariableDeclaratorSyntax || n :? SingleVariableDesignationSyntax then
                            leftBehind.Add (struct (b.Count - 1, Terms.label label))
                        count <- count + 1
                    | _ ->
                        if wordToken t then words.Append(' ').Append (t.ValueText) |> ignore
            match n with
            | :? ThrowStatementSyntax as s when isNull s.Expression -> rethrows <- rethrows + 1
            | :? CatchClauseSyntax -> rethrows <- before
            | _ -> ()
            let rethrows = rethrows > before
            let kind = n.Kind ()
            if scopes.Contains kind then leftBehind.RemoveRange (left, leftBehind.Count - left)
            let leaks = leftBehind.Count > left
            let containsHelper = helpers <> helpersBefore
            let root =
                match n with
                | _ when containsHelper -> false
                | :? ExpressionSyntax -> hole <> TermFlags.None && not leaks
                | :? StatementSyntax -> not (unmovable.Contains kind) && not jump && not rethrows && not leaks
                | _ -> false
            let flags =
                hole
                ||| (if root then TermFlags.Root else TermFlags.None)
                ||| (if wrappers.Contains kind then TermFlags.Wrapper else TermFlags.None)
                ||| (if kind = SyntaxKind.Block then TermFlags.Sequence else TermFlags.None)
                ||| (if scope n then TermFlags.Scope else TermFlags.None)
            b.Finish (node, Terms.label (string words), count, flags)
            match n with
            | :? StatementSyntax as s when leaks && not containsHelper && not jump && not rethrows && movableDeclaration s ->
                let binders = [ for k in left .. leftBehind.Count - 1 -> leftBehind[k] ]
                if binders |> List.forall (fun (struct (_, label)) -> not (captured.Contains label)) then
                    b.Mark (node, TermFlags.Declares)
                    for struct (i, _) in binders do b.Mark (i, TermFlags.Outlives)
            | _ -> ()
            jump
    let top = b.Add (0, 0)
    for body in bodies do build body body |> ignore
    b.Finish (top, Terms.label Terms.bodyText, bodies.Length, TermFlags.None)
    Canonical.apply rewrites b.Term


/// e without the parentheses and ! around it, which change nothing it names.
let rec private bare (e: ExpressionSyntax) =
    LargeStack.guard ()
    match e with
    | :? ParenthesizedExpressionSyntax as p -> bare p.Expression
    | :? PostfixUnaryExpressionSyntax as u when u.IsKind SyntaxKind.SuppressNullableWarningExpression -> bare u.Operand
    | _ -> e

let private isSelf e =
    match bare e with
    | :? ThisExpressionSyntax
    | :? BaseExpressionSyntax -> true
    | _ -> false

/// The receiver e names. A field reached through this is the receiver its
/// bare name is, unless a local hides that.
let private receiver (locals: Set<string>) (e: ExpressionSyntax) =
    match bare e with
    | e when isSelf e -> Some Self
    | :? IdentifierNameSyntax as i -> Some (Named i.Identifier.ValueText)
    | :? MemberAccessExpressionSyntax as m when isSelf m.Expression && not (locals.Contains m.Name.Identifier.ValueText) -> Some (Named m.Name.Identifier.ValueText)
    | _ -> None

/// The member an assignment side names: one of a receiver, or a name that is
/// no local, which C# reaches through this.
let private memberOf (locals: Set<string>) (e: ExpressionSyntax) =
    match bare e with
    | :? IdentifierNameSyntax as i when not (locals.Contains i.Identifier.ValueText) -> Some (Self, i.Identifier.ValueText)
    | :? MemberAccessExpressionSyntax as m when m.IsKind SyntaxKind.SimpleMemberAccessExpression ->
        receiver locals m.Expression |> Option.map (fun r -> r, m.Name.Identifier.ValueText)
    | _ -> None

/// The member a copy reads: as memberOf, through ?. too, with or without a
/// literal after ??.
let rec private sourceOf locals (e: ExpressionSyntax) =
    LargeStack.guard ()
    match bare e with
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.CoalesceExpression && (b.Right :? LiteralExpressionSyntax) -> sourceOf locals b.Left
    | :? ConditionalAccessExpressionSyntax as c ->
        match c.WhenNotNull with
        | :? MemberBindingExpressionSyntax as m -> receiver locals c.Expression |> Option.map (fun r -> r, m.Name.Identifier.ValueText)
        | _ -> None
    | e -> memberOf locals e

let private copy target name source =
    match source with
    | Some (from, other) when other = name && from <> target -> [ { Source = from; Target = target; Member = name } ]
    | _ -> []

/// The receiver a change to e, or to what it holds, is a change to.
let rec private receiverOf (locals: Set<string>) (e: ExpressionSyntax) =
    LargeStack.guard ()
    match receiver locals e with
    | Some r -> [ r ]
    | None ->
        match bare e with
        | :? MemberAccessExpressionSyntax as m -> receiverOf locals m.Expression
        | :? ElementAccessExpressionSyntax as a -> receiverOf locals a.Expression
        | :? CastExpressionSyntax as c -> receiverOf locals c.Expression
        | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AsExpression -> receiverOf locals b.Left
        | :? MemberBindingExpressionSyntax
        | :? ElementBindingExpressionSyntax ->
            // the ?. a binding follows: in a?.b?.Run(), .b starts the inner one and follows a's
            e.Ancestors ()
            |> Seq.tryPick (function
                | :? ConditionalAccessExpressionSyntax as c when c.WhenNotNull.Span.Contains e.Span -> Some (receiverOf locals c.Expression)
                | _ -> None)
            |> Option.defaultValue []
        | :? ConditionalAccessExpressionSyntax as c -> receiverOf locals c.Expression
        | _ -> []

/// The objects whose members a change through e reaches.
let private objectOf locals (e: ExpressionSyntax) =
    match bare e with
    | :? MemberAccessExpressionSyntax as m -> receiverOf locals m.Expression
    | e -> receiverOf locals e

/// What assigning to e may change: a bare member name is a member of this
/// and may be a receiver too.
let rec private recordAssignment (writes: ResizeArray<Receiver>) (locals: Set<string>) (e: ExpressionSyntax) =
    LargeStack.guard ()
    match bare e with
    | :? IdentifierNameSyntax as i when not (locals.Contains i.Identifier.ValueText) ->
        writes.Add Self
        writes.Add (Named i.Identifier.ValueText)
    | :? TupleExpressionSyntax as tuple ->
        for arg in tuple.Arguments do recordAssignment writes locals arg.Expression
    | :? MemberAccessExpressionSyntax as m when isSelf m.Expression ->
        writes.Add Self
        writes.AddRange (receiverOf locals m)
    | e -> writes.AddRange (objectOf locals e)

let private increments = set [ SyntaxKind.PreIncrementExpression; SyntaxKind.PreDecrementExpression; SyntaxKind.PostIncrementExpression; SyntaxKind.PostDecrementExpression ]

/// The receivers evaluating e may change: by assignment, ++ or --, a ref or
/// out argument, a call on them, or a call they are handed to, lambdas aside.
let private changedBy locals (e: ExpressionSyntax) =
    let writes = ResizeArray<Receiver> ()
    let compiled (d: SyntaxNode) =
        match d with
        | :? InvocationExpressionSyntax as call -> (match call.Expression with :? SimpleNameSyntax as s -> compileTime.Contains s.Identifier.ValueText | _ -> false)
        | _ -> false
    for d in e.DescendantNodesAndSelf (fun d -> not (d :? AnonymousFunctionExpressionSyntax || compiled d)) do
        match d with
        // an initializer assigns to members of the object it builds
        | :? AssignmentExpressionSyntax as a when (a.Parent :? InitializerExpressionSyntax) -> ()
        | :? AssignmentExpressionSyntax as a -> recordAssignment writes locals a.Left
        | :? ArgumentSyntax as a when a.RefKindKeyword.IsKind SyntaxKind.RefKeyword || a.RefKindKeyword.IsKind SyntaxKind.OutKeyword ->
            recordAssignment writes locals a.Expression
        | :? ArgumentSyntax as a when (a.Parent :? ArgumentListSyntax) -> writes.AddRange (receiver locals a.Expression |> Option.toList)
        | :? PrefixUnaryExpressionSyntax as u when increments.Contains (u.Kind ()) -> recordAssignment writes locals u.Operand
        | :? PostfixUnaryExpressionSyntax as u when increments.Contains (u.Kind ()) -> recordAssignment writes locals u.Operand
        | :? InvocationExpressionSyntax as call when not (compiled call) ->
            match bare call.Expression with
            | :? SimpleNameSyntax -> writes.Add Self
            | callee -> writes.AddRange (objectOf locals callee)
        | _ -> ()
    List.ofSeq (Seq.distinct writes)

let private ownsCopies (d: SyntaxNode) = d :? StatementSyntax || d :? AnonymousFunctionExpressionSyntax

/// The copies a statement makes, in order: an assignment's, and those of the
/// object initializers in it, with what each other value there may change. A
/// nested statement or lambda has its own.
let private stepsOf locals (s: SyntaxNode) =
    let assigned =
        match s with
        | :? ExpressionStatementSyntax as e ->
            match e.Expression with
            | :? AssignmentExpressionSyntax as a when a.IsKind SyntaxKind.SimpleAssignmentExpression ->
                match memberOf locals a.Left with
                | Some (target, name) ->
                    // Next = Next.Next puts another object in Next's place
                    let writes = ResizeArray<Receiver> ()
                    recordAssignment writes locals a.Left
                    (copy target name (sourceOf locals a.Right) |> List.map Copies) @ [ Changes (writes |> Seq.filter ((<>) target) |> List.ofSeq) ]
                | None -> []
            | _ -> []
        | _ -> []
    let initialized =
        [ for d in s.DescendantNodes (fun d -> d = s || not (ownsCopies d)) do
              match d with
              | :? BaseObjectCreationExpressionSyntax as c when not (isNull c.Initializer) && c.Initializer.IsKind SyntaxKind.ObjectInitializerExpression ->
                  let typeName = match c with :? ObjectCreationExpressionSyntax as o -> o.Type.ToString () | _ -> "new()"
                  let target = Created (typeName, startLine c, startColumn c)
                  for e in c.Initializer.Expressions do
                      match e with
                      | :? AssignmentExpressionSyntax as a when (a.Left :? IdentifierNameSyntax) ->
                          match copy target (a.Left :?> IdentifierNameSyntax).Identifier.ValueText (sourceOf locals a.Right) with
                          | [] -> yield Changes (changedBy locals a.Right)
                          | copies -> yield! List.map Copies copies
                      | _ -> ()
              | _ -> () ]
    assigned @ initialized

/// The statement a copy belongs to, an arrow body's expression being one.
let private statementOf (n: SyntaxNode) (d: SyntaxNode) =
    d.AncestorsAndSelf () |> Seq.tryFind (fun a -> a :? StatementSyntax || a :? ArrowExpressionClauseSyntax || a = n)

/// The block a statement stands in; one standing alone is a block of its own.
let private blockOf (s: SyntaxNode) =
    match s.Parent with
    | :? BlockSyntax
    | :? SwitchSectionSyntax -> s.Parent
    | _ -> s

let private statementsOf (block: SyntaxNode) =
    match block with
    | :? BlockSyntax
    | :? SwitchSectionSyntax -> [ for c in block.ChildNodes () do if c :? StatementSyntax then c ]
    | _ -> [ block ]

/// The locals n can name, its own and those of the definitions around a local
/// function, @ aside.
let private visible (own: Set<string>) (n: SyntaxNode) =
    let around = if isHelper n then n.Ancestors () |> Seq.filter isUnitNode |> Seq.map locals |> Set.unionMany else Set.empty
    own + around |> Set.map _.TrimStart('@')

/// The blocks under n that copy at least two members, helpers aside.
let private copyBlocks locals (n: SyntaxNode) =
    within isHelper n
    |> Seq.filter (fun d ->
        match d with
        | :? ExpressionStatementSyntax as e -> e.Expression :? AssignmentExpressionSyntax
        | :? BaseObjectCreationExpressionSyntax as c -> not (isNull c.Initializer)
        | _ -> false)
    |> Seq.choose (statementOf n >> Option.map blockOf)
    |> Seq.distinct
    |> Seq.map (fun block -> [| for s in statementsOf block -> { Line = startLine s; EndLine = endLine s; Steps = stepsOf locals s } |])
    |> Seq.filter (fun statements -> statements |> Array.sumBy (fun s -> (CopyStep.copies s.Steps).Length) >= 2)
    |> List.ofSeq

let private unitOf fieldsOf statics (marks: Set<string>) (n: SyntaxNode) : ParsedUnit =
    let helpers = n.DescendantNodes (fun d -> d = n || not (isHelper d)) |> Seq.filter isHelper |> List.ofSeq
    let helperSpans = helpers |> List.map _.FullSpan
    let ts = tokensOf helperSpans n
    let name, kind = nameAndKind n
    let attrs = attributes n
    let kind = if kind = "method" && attrs |> List.exists (isTestAttribute marks "cs") then "test" else kind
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
    let scope: FieldScope = fieldsOf n
    let tokensOfKind kinds = textsOfKind kinds ts
    { Name = name
      Kind = kind
      Container = containerOf n
      FieldOwner = scope.Owner
      Line = startLine n
      Column = startColumn n
      EndLine = endLine n
      EndColumn = endColumn n
      Helpers = helpers |> List.map (fun h -> startLine h, endLine h)
      Params = paramCount n
      Private = isPrivate n
      Pinned = pinned n name
      Fixture = isFixture "cs" kind name attrs
      Operators = tokensOfKind [ Keyword; Operator ]
      Operands = tokensOfKind [ Identifier; Literal; StringLiteral ]
      Decisions = decisions isHelper n
      Flow = flow isHelper n
      Lloc = lloc isHelper n
      Tokens = normalize ls code
      BodyTokens = bodyTokens structure (Set.map unescaped ls) (nameUses (says statics ls) n) scope (bodyCode helperSpans n)
      CopyBlocks = copyBlocks (visible ls n) n
      Spellings = Map.empty
      Term = Some (termOf ls (bodyNodes n))
      References =
        let declared = declaredToken n |> Option.map token
        let own (t: Token) = declared |> Option.exists (fun d -> d.Line = t.Line && d.Column = t.Column)
        references ls (ts |> List.filter (own >> not))
      TestFacts = if kind = "test" then Some (RoslynTests.facts tests marks n attrs (declaredToken n |> Option.map _.ValueText |> Option.defaultValue name) (paramCount n > 0)) else None }

// --- lint -----------------------------------------------------------------

let private hasComment (t: SyntaxToken) =
    Seq.append t.LeadingTrivia t.TrailingTrivia
    |> Seq.exists (fun tr -> tr.IsKind SyntaxKind.SingleLineCommentTrivia || tr.IsKind SyntaxKind.MultiLineCommentTrivia)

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
        match Option.ofObj c.Declaration |> Option.map _.Identifier.Text |> Option.filter ((<>) "") with
        | None -> true
        | Some name -> not (passesWhole name e)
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

/// The // comments alone on their lines (line, column, text after the slashes).
let private lineComments (root: SyntaxNode) =
    let source = root.SyntaxTree.GetText ()
    root.DescendantTrivia ()
    |> Seq.filter (fun t -> t.IsKind SyntaxKind.SingleLineCommentTrivia)
    |> Seq.choose (fun t ->
        let p = root.SyntaxTree.GetLineSpan(t.Span).StartLinePosition
        let before = source.Lines[p.Line].ToString().Substring (0, p.Character)
        if System.String.IsNullOrWhiteSpace before then Some (p.Line + 1, p.Character + 1, t.ToString().TrimStart '/') else None)

let private lints path (root: SyntaxNode) =
    let at = findingAt path
    [ for n in root.DescendantNodes () do
          match conditionOf n |> Option.map (fun c -> c, logicalCount c) with
          | Some (c, count) when count >= Lint.conditionLimit -> yield Lint.complexCondition path (startLine c) (startColumn c) count
          | _ -> ()
          match n with
          | :? CatchClauseSyntax as c when not (isNull c.Block) && c.Block.Statements.Count = 0 && not (hasComment c.Block.CloseBraceToken) && not (hasComment c.Block.OpenBraceToken) ->
              yield at "empty-catch" n
          | :? ThrowStatementSyntax as t when (t.Expression :? IdentifierNameSyntax) ->
              let name = (t.Expression :?> IdentifierNameSyntax).Identifier.Text
              let caught =
                  n.Ancestors () |> Seq.tryPick (function :? CatchClauseSyntax as c -> Some c | _ -> None)
                  |> Option.bind (fun c -> Option.ofObj c.Declaration) |> Option.map _.Identifier.Text
              if caught = Some name then yield at "rethrow-caught" n
          | :? ThrowStatementSyntax as t when dropsCaught n t.Expression -> yield at "throw-without-inner" n
          | :? ThrowExpressionSyntax as t when dropsCaught n t.Expression -> yield at "throw-without-inner" n
          | :? MethodDeclarationSyntax as m ->
              if m.Modifiers |> Seq.exists (fun t -> t.Text = "async") && m.ReturnType.ToString () = "void" then
                  let ps = m.ParameterList.Parameters
                  let handler = ps.Count = 2 && not (isNull ps[1].Type) && ps[1].Type.ToString().EndsWith "EventArgs"
                  if not handler then yield at "async-void" n
              if m.Modifiers |> Seq.exists (fun t -> t.Text = "public") then
                  let documented =
                      m.GetLeadingTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.SingleLineDocumentationCommentTrivia || t.IsKind SyntaxKind.MultiLineDocumentationCommentTrivia)
                  if not documented then yield at "missing-docstring" n
          | :? InvocationExpressionSyntax as i ->
              let callee = i.Expression.ToString ()
              if callee = "GC.Collect" || callee = "System.GC.Collect" then yield at "gc-collect" n
              match i.Expression with
              | :? MemberAccessExpressionSyntax as m when i.ArgumentList.Arguments.Count = 0 ->
                  let blocking =
                      m.Name.Identifier.Text = "Wait"
                      || m.Name.Identifier.Text = "GetResult" && m.Expression.ToString().EndsWith "GetAwaiter()"
                  if blocking then yield at "blocking-wait" n
              | _ -> ()
          | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.EqualsExpression || b.IsKind SyntaxKind.NotEqualsExpression ->
              if isBoolLiteral b.Left || isBoolLiteral b.Right then yield at "bool-literal-comparison" n
              if comparesCountWithNone b then yield at "count-for-any" n
          | :? BinaryExpressionSyntax as b when comparesCountWithNone b -> yield at "count-for-any" n
          | :? AssignmentExpressionSyntax as a when a.IsKind SyntaxKind.AddAssignmentExpression && inLoopBody n && isStringValue a.Right ->
              yield at "string-concat-in-loop" n
          | _ -> () ]
    @ Lint.commentedOutCode path looksLikeCode (lineComments root)

// --- the file -------------------------------------------------------------

let private commentKinds =
    set [ SyntaxKind.SingleLineCommentTrivia
          SyntaxKind.MultiLineCommentTrivia
          SyntaxKind.SingleLineDocumentationCommentTrivia
          SyntaxKind.MultiLineDocumentationCommentTrivia
          SyntaxKind.DisabledTextTrivia ]

/// The file at path; marks are the attributes that make a method a test.
let parse (marks: Set<string>) (path: string) (source: string) : ParsedFile =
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
        |> Seq.map (fun n -> startLine n, endLine n)
        |> List.ofSeq
    let comments =
        trivia
        |> Seq.filter (fun t -> t.IsKind SyntaxKind.SingleLineCommentTrivia || t.IsKind SyntaxKind.MultiLineCommentTrivia)
        |> Seq.map (fun t ->
            let p = tree.GetLineSpan t.Span
            p.StartLinePosition.Line + 1, p.StartLinePosition.Character + 1, t.ToString ())
    let nodes = root.DescendantNodes () |> List.ofSeq
    let fileTokens = allTokens |> List.map token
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
      Units = nodes |> List.filter isUnitNode |> List.map (unitOf (fieldsByType fields) (staticsOf nodes) marks)
      Tokens = normalize (locals root) fileTokens
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Lints = lints path root }

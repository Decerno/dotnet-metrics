/// The Visual Basic adapter: Roslyn's VB syntax tree read into the model the
/// metrics share.
///
/// The decision table (cyclomatic complexity), one each:
///   If and ElseIf (block or single-line), If(c, a, b), If(a, b), While,
///   Do...Loop, For, For Each, Catch, a Case other than Case Else, AndAlso,
///   OrElse, ?.
///
/// Cognitive complexity: If, ternary If, Select Case, loops and Catch add 1
/// plus nesting depth; ElseIf adds a flat 1; a run of like logical operators
/// adds a flat 1; GoTo adds a flat 1; lambdas add nothing but nest what they
/// hold. VB has no local functions, so a unit has no helpers.
module DotnetMetrics.VisualBasic

open System
open System.Collections.Generic
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.VisualBasic
open Microsoft.CodeAnalysis.VisualBasic.Syntax
open DotnetMetrics.Acts
open DotnetMetrics.Syntax
open DotnetMetrics.Roslyn

let private parseOptions = VisualBasicParseOptions (LanguageVersion.Latest, DocumentationMode.Parse)

// --- tokens ---------------------------------------------------------------

let private literalKinds =
    set [ SyntaxKind.IntegerLiteralToken
          SyntaxKind.DecimalLiteralToken
          SyntaxKind.FloatingLiteralToken
          SyntaxKind.DateLiteralToken
          SyntaxKind.CharacterLiteralToken
          SyntaxKind.TrueKeyword
          SyntaxKind.FalseKeyword
          SyntaxKind.NothingKeyword ]

let private stringKinds =
    set [ SyntaxKind.StringLiteralToken
          SyntaxKind.InterpolatedStringTextToken
          SyntaxKind.DollarSignDoubleQuoteToken
          SyntaxKind.DoubleQuoteToken ]

let private closing = set [ SyntaxKind.CloseParenToken; SyntaxKind.CloseBraceToken; SyntaxKind.CommaToken ]

/// Keywords that compute rather than direct, VB's operators and conversions;
/// openers, the statement separator and NameOf, which don't. Any case.
let private structure =
    let operators =
        set [ "and"; "andalso"; "or"; "orelse"; "xor"; "not"; "is"; "isnot"; "like"; "mod"; "typeof"; "new"; "gettype"; "await"
              "ctype"; "directcast"; "trycast"; "cbool"; "cbyte"; "cchar"; "cdate"; "cdbl"; "cdec"; "cint"; "clng"; "cobj"
              "csbyte"; "cshort"; "csng"; "cstr"; "cuint"; "culng"; "cushort" ]
    let lowered = structural operators (set [ "("; "{"; ":"; "nameof" ])
    fun (t: Token) -> lowered { t with Text = t.Text.ToLowerInvariant () }

let private tokenKind (t: SyntaxToken) =
    let k = t.Kind ()
    if k = SyntaxKind.IdentifierToken then Identifier
    elif literalKinds.Contains k then Literal
    elif stringKinds.Contains k then StringLiteral
    elif SyntaxFacts.IsKeywordKind k then Keyword
    elif closing.Contains k then Closing
    else Operator

let private token (t: SyntaxToken) =
    let span = t.SyntaxTree.GetLineSpan t.Span
    { Kind = tokenKind t
      Text = t.ValueText |> fun v -> if tokenKind t = Identifier then v else t.Text
      Line = span.StartLinePosition.Line + 1
      Column = span.StartLinePosition.Character + 1 }

let private ignoredTokens =
    set [ SyntaxKind.EndOfFileToken; SyntaxKind.StatementTerminatorToken; SyntaxKind.EmptyToken ]

let private tokensOf (n: SyntaxNode) =
    n.DescendantTokens ()
    |> Seq.filter (fun t -> not (ignoredTokens.Contains (t.Kind ())) && not t.IsMissing && t.Span.Length > 0)
    |> Seq.map token
    |> List.ofSeq

let private declaredNames (n: SyntaxNode) : string seq =
    match n with
    | :? ParameterSyntax as p -> [ p.Identifier.Identifier.ValueText ]
    | :? VariableDeclaratorSyntax as v -> v.Names |> Seq.map _.Identifier.ValueText
    | :? ForOrForEachStatementSyntax as f ->
        match f with
        | :? ForStatementSyntax as f -> f.ControlVariable
        | f -> (f :?> ForEachStatementSyntax).ControlVariable
        |> function
            // another is a declarator, a node of its own
            | :? IdentifierNameSyntax as i -> [ i.Identifier.ValueText ]
            | _ -> []
    | :? CatchStatementSyntax as c when not (isNull c.IdentifierName) -> [ c.IdentifierName.Identifier.ValueText ]
    | :? CollectionRangeVariableSyntax as r -> [ r.Identifier.Identifier.ValueText ]
    | :? ExpressionRangeVariableSyntax as r when not (isNull r.NameEquals) -> [ r.NameEquals.Identifier.Identifier.ValueText ]
    | _ -> []

let private locals (n: SyntaxNode) =
    n.DescendantNodesAndSelf ()
    |> Seq.collect declaredNames
    |> Seq.filter (fun s -> s <> "" && s |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '_'))
    |> Set.ofSeq

/// Does id, a field's name, name a member of an anonymous object too, as in
/// New With {Price}, New With {Me.Price} and a query's Select x, Price?
let private namesMember (id: IdentifierNameSyntax) =
    let read: SyntaxNode =
        match id.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Name, id) -> m
        | _ -> id
    match read.Parent with
    | :? InferredFieldInitializerSyntax -> true
    | :? ExpressionRangeVariableSyntax as v when isNull v.NameEquals ->
        match v.Parent with
        | :? SelectClauseSyntax as s -> s.Variables.Count > 1
        | _ -> true
    | _ -> false

/// An identifier naming a parameter or a type.
let private namesOther (id: IdentifierNameSyntax) =
    id.Parent :? NameColonEqualsSyntax || SyntaxFacts.IsInTypeOnlyContext id

let private lower (name: string) = name.ToLowerInvariant ()

let private ownerOf (t: TypeBlockSyntax) =
    let arity (t: TypeBlockSyntax) = if isNull t.BlockStatement.TypeParameterList then 0 else t.BlockStatement.TypeParameterList.Parameters.Count
    let names (n: NameSyntax) = n.DescendantTokens () |> Seq.map _.ValueText |> String.concat ""
    t
    |> pathOf (function
        | :? NamespaceBlockSyntax as n -> Some (lower (names n.NamespaceStatement.Name))
        | :? TypeBlockSyntax as t -> Some $"{lower t.BlockStatement.Identifier.ValueText}`{arity t}"
        | _ -> None)

let private fields (t: TypeBlockSyntax) =
    seq {
        for memberNode in t.Members do
            match memberNode with
            | :? FieldDeclarationSyntax as f ->
                for d in f.Declarators do
                    for v in d.Names do yield lower v.Identifier.ValueText
            | :? PropertyStatementSyntax as p -> yield lower p.Identifier.ValueText
            | :? PropertyBlockSyntax as p -> yield lower p.PropertyStatement.Identifier.ValueText
            | _ -> ()
    }

let private reach (id: IdentifierNameSyntax) =
    if namesOther id || namesMember id || id.Parent :? QualifiedNameSyntax then Elsewhere
    else
        match id.Parent with
        | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Name, id) ->
            match m.Expression with
            | :? MeExpressionSyntax
            | :? MyClassExpressionSyntax when m.IsKind SyntaxKind.SimpleMemberAccessExpression -> Through m.Expression
            | _ -> Elsewhere
        | :? NamedFieldInitializerSyntax as f when obj.ReferenceEquals (f.Name, id) -> Elsewhere
        | _ -> Bare

let private localsOf: Locals =
    { Names = declaredNames >> Seq.map lower
      Owner =
        function
        | :? ParameterSyntax as p -> Some p.Parent.Parent.Parent
        | :? VariableDeclaratorSyntax as v when (v.Parent :? LocalDeclarationStatementSyntax) ->
            match v.Parent.Parent with
            | :? MethodBlockBaseSyntax
            | :? MultiLineLambdaExpressionSyntax as owner -> Some owner
            | _ -> None
        | _ -> None
      IsNested = fun n -> n :? LambdaExpressionSyntax || n :? QueryExpressionSyntax
      DeclaresMore = fun n -> n :? QueryExpressionSyntax
      // the model reads an ElseIf's and Loop's line as part of the block before it
      LineStart =
        function
        | :? ElseIfStatementSyntax as e -> Some e.Parent.Parent.SpanStart
        | :? LoopStatementSyntax as l -> Some l.Parent.SpanStart
        | :? StatementSyntax as s -> Some s.SpanStart
        | _ -> None }

/// Whether a local hides a name, in lower case, at the node that reads it. A
/// getter may assign its result to its own name, a setter's value needs no
/// declaration, and a query declares names in more ways than declaredNames reads.
let private hiddenIn (model: Lazy<SemanticModel>) name (n: SyntaxNode) =
    let own = lower name
    let maybeLocal name (id: SyntaxNode) = name = own || name = "value" || id.Ancestors () |> Seq.exists (fun a -> a :? QueryExpressionSyntax)
    isLocalIn localsOf (fun name position -> hidden model.Value (fun _ -> false) name position) maybeLocal n

/// The variable of a For or Catch, which may be declared there though it is
/// written as a read is.
let private declaresHere (id: IdentifierNameSyntax) =
    match id.Parent with
    | :? ForStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, id)
    | :? ForEachStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, id)
    | :? CatchStatementSyntax as c -> obj.ReferenceEquals (c.IdentifierName, id)
    | _ -> false

/// Where n names fields of the type around it, and where a name is no local
/// though n declares one of that name, as own tells. No local is generic.
let private fieldRolesOf (isHidden: string -> SyntaxNode -> bool) (own: Set<string>) (fields: HashSet<string>) (n: SyntaxNode) =
    let isHidden name (id: SyntaxNode) =
        match id with
        | :? GenericNameSyntax -> false
        | :? IdentifierNameSyntax as i when not (fields.Contains name) && declaresHere i -> true
        | _ -> isHidden name id
    n.DescendantNodes ()
    |> Seq.choose (function
        | :? IdentifierNameSyntax as id -> Some (lower id.Identifier.ValueText, id :> SyntaxNode, reach id)
        | :? GenericNameSyntax as g when (g.Parent :? InvocationExpressionSyntax) -> Some (lower g.Identifier.ValueText, g, Bare)
        | _ -> None)
    |> fieldRoles isHidden own.Contains (fun name id reach -> fields.Contains name && (reach <> Bare || not (isHidden name id)))

/// Marks each = in n that compares, as in Return Low = 0 or Case = 0.
let private markComparisons (n: SyntaxNode) (roles: FieldRoles) =
    for t in n.DescendantTokens () do
        if t.IsKind SyntaxKind.EqualsToken && (t.Parent :? BinaryExpressionSyntax || t.Parent :? RelationalCaseClauseSyntax) then
            let { Line = line; Column = column } = token t
            roles[struct (line, column)] <- BodyRole.Comparison
    roles

/// What each type the file declares holds that its name reaches: Shared
/// members, a module's members, constants, enum members and nested types, by
/// type name, whatever its case.
let private staticsOf (nodes: SyntaxNode seq) =
    let statics = Dictionary<string, HashSet<string>> (System.StringComparer.OrdinalIgnoreCase)
    let add (name: SyntaxToken) (names: string seq) =
        let key = name.ValueText
        if not (statics.ContainsKey key) then statics[key] <- HashSet<string> (System.StringComparer.OrdinalIgnoreCase)
        statics[key].UnionWith names
    let shared (modifiers: SyntaxTokenList) = modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.SharedKeyword || t.IsKind SyntaxKind.ConstKeyword)
    let membersOf all (members: SyntaxList<StatementSyntax>) =
        [ for m in members do
              match m with
              | :? MethodBlockBaseSyntax as b ->
                  match b.BlockStatement with
                  | :? MethodStatementSyntax as s when all || shared s.Modifiers -> yield s.Identifier.ValueText
                  | _ -> ()
              | :? MethodStatementSyntax as s when all || shared s.Modifiers -> yield s.Identifier.ValueText
              | :? PropertyBlockSyntax as p when all || shared p.PropertyStatement.Modifiers -> yield p.PropertyStatement.Identifier.ValueText
              | :? PropertyStatementSyntax as p when all || shared p.Modifiers -> yield p.Identifier.ValueText
              | :? FieldDeclarationSyntax as f when all || shared f.Modifiers ->
                  for d in f.Declarators do
                      for v in d.Names -> v.Identifier.ValueText
              | :? TypeBlockSyntax as t -> yield t.BlockStatement.Identifier.ValueText
              | :? EnumBlockSyntax as e -> yield e.EnumStatement.Identifier.ValueText
              | _ -> () ]
    for n in nodes do
        match n with
        | :? EnumBlockSyntax as e -> add e.EnumStatement.Identifier [ for m in e.Members do match m with :? EnumMemberDeclarationSyntax as v -> yield v.Identifier.ValueText | _ -> () ]
        | :? ModuleBlockSyntax as m -> add m.BlockStatement.Identifier (membersOf true m.Members)
        | :? TypeBlockSyntax as t -> add t.BlockStatement.Identifier (membersOf false t.Members)
        | _ -> ()
    statics

/// The modules the file declares, whatever their case.
let private modulesOf (nodes: SyntaxNode seq) =
    HashSet<string> (nodes |> Seq.choose (function :? ModuleBlockSyntax as m -> Some m.BlockStatement.Identifier.ValueText | _ -> None), System.StringComparer.OrdinalIgnoreCase)

/// The fields and properties the file declares, whatever their case, less
/// the names it declares methods under.
let private valuesOf (nodes: SyntaxNode seq) =
    let values = HashSet<string> (System.StringComparer.OrdinalIgnoreCase)
    let methods = HashSet<string> (System.StringComparer.OrdinalIgnoreCase)
    for n in nodes do
        match n with
        | :? FieldDeclarationSyntax as f ->
            for d in f.Declarators do
                for v in d.Names do values.Add v.Identifier.ValueText |> ignore
        | :? PropertyStatementSyntax as p -> values.Add p.Identifier.ValueText |> ignore
        | :? MethodStatementSyntax as m -> methods.Add m.Identifier.ValueText |> ignore
        | _ -> ()
    values.ExceptWith methods
    values

/// What a name under n says, other than a value: a label, the method an
/// invocation names, or a type. A namespace or containing type before a type
/// is a label, and so is the receiver of a member that a type of the file
/// declares Shared under that receiver's name. A local can have a type of its
/// own name, but never a module, which it hides. VB indexes and calls alike:
/// a local, or a field or property the file declares, is indexed.
let private says (statics: Dictionary<string, HashSet<string>>) (modules: HashSet<string>) (values: HashSet<string>) (isLocal: SimpleNameSyntax -> bool) (mark: SyntaxToken -> NameUse -> unit) (n: SyntaxNode) =
    match n with
    | :? SimpleNameSyntax as name when (match name.Parent with :? QualifiedNameSyntax as q -> obj.ReferenceEquals (q.Left, name) | _ -> false) -> mark name.Identifier NameUse.Label
    | :? SimpleNameSyntax as name when SyntaxFacts.IsInTypeOnlyContext name ->
        mark name.Identifier NameUse.TypeName
    | :? IdentifierNameSyntax as id when namesOther id -> mark id.Identifier NameUse.Label
    | :? InvocationExpressionSyntax as call ->
        match call.Expression with
        | :? SimpleNameSyntax as s when not (isLocal s || values.Contains s.Identifier.ValueText) -> mark s.Identifier NameUse.Call
        | :? MemberAccessExpressionSyntax as m when not (values.Contains m.Name.Identifier.ValueText) -> mark m.Name.Identifier NameUse.Call
        | _ -> ()
    | :? MemberAccessExpressionSyntax as m ->
        match m.Expression with
        | :? IdentifierNameSyntax as receiver when not (isLocal receiver && modules.Contains receiver.Identifier.ValueText) ->
            match statics.TryGetValue receiver.Identifier.ValueText with
            | true, members when members.Contains m.Name.Identifier.ValueText -> mark receiver.Identifier NameUse.Label
            | _ -> ()
        | _ -> ()
    | _ -> ()

/// The first spelling of each call, type and field the code names, by the
/// lower case body tokens spell it in.
let private spellingsOf (uses: NameUses) (fields: FieldRoles) (code: Token seq) =
    let reported (t: Token) =
        let at = struct (t.Line, t.Column)
        fields.ContainsKey at || (match uses.TryGetValue at with | true, said -> said <> NameUse.Label | _ -> false)
    code
    |> Seq.filter (fun t -> t.Kind = Identifier && reported t)
    |> Seq.fold (fun (m: Map<string, string>) t -> if m.ContainsKey (lower t.Text) then m else m.Add (lower t.Text, t.Text)) Map.empty

// --- decisions and flow ---------------------------------------------------

let private decision (n: SyntaxNode) =
    match n.Kind () with
    | SyntaxKind.MultiLineIfBlock
    | SyntaxKind.SingleLineIfStatement -> Some "if"
    | SyntaxKind.ElseIfBlock -> Some "elseif"
    | SyntaxKind.TernaryConditionalExpression -> Some "?:"
    | SyntaxKind.BinaryConditionalExpression -> Some "??"
    | SyntaxKind.WhileBlock -> Some "while"
    | SyntaxKind.SimpleDoLoopBlock
    | SyntaxKind.DoWhileLoopBlock
    | SyntaxKind.DoUntilLoopBlock
    | SyntaxKind.DoLoopWhileBlock
    | SyntaxKind.DoLoopUntilBlock -> Some "do"
    | SyntaxKind.ForBlock -> Some "for"
    | SyntaxKind.ForEachBlock -> Some "foreach"
    | SyntaxKind.CatchBlock -> Some "catch"
    | SyntaxKind.CaseBlock -> Some "case"
    | SyntaxKind.AndAlsoExpression -> Some "andalso"
    | SyntaxKind.OrElseExpression -> Some "orelse"
    | SyntaxKind.ConditionalAccessExpression -> Some "?."
    | _ -> None

let private decisions stop (n: SyntaxNode) = within stop n |> Seq.choose decision |> List.ofSeq

let private logical (n: SyntaxNode) =
    n.IsKind SyntaxKind.AndAlsoExpression || n.IsKind SyntaxKind.OrElseExpression || n.IsKind SyntaxKind.BinaryConditionalExpression

let private loop (n: SyntaxNode) =
    n :? WhileBlockSyntax || n :? DoLoopBlockSyntax || n :? ForOrForEachBlockSyntax

let rec private flow (stop: SyntaxNode -> bool) (n: SyntaxNode) : Flow =
    LargeStack.guard ()
    let children (x: SyntaxNode) = x.ChildNodes () |> Seq.filter (stop >> not) |> Seq.map (flow stop) |> Cognitive.sequence
    let all (xs: SyntaxNode seq) = xs |> Seq.filter (fun x -> not (isNull x || stop x)) |> Seq.map (flow stop) |> Cognitive.sequence
    let ofNode (x: SyntaxNode) = if isNull x || stop x then Leaf else flow stop x
    match n with
    | :? MultiLineIfBlockSyntax as b ->
        let elseFlow = if isNull b.ElseBlock then Leaf else Else (all (b.ElseBlock.Statements |> Seq.cast))
        let chain =
            Seq.foldBack
                (fun (ei: ElseIfBlockSyntax) rest -> Else (If (ofNode ei.ElseIfStatement.Condition, all (ei.Statements |> Seq.cast), rest)))
                b.ElseIfBlocks
                elseFlow
        If (ofNode b.IfStatement.Condition, all (b.Statements |> Seq.cast), chain)
    | :? SingleLineIfStatementSyntax as s ->
        let elseFlow = if isNull s.ElseClause then Leaf else Else (all (s.ElseClause.Statements |> Seq.cast))
        If (ofNode s.Condition, all (s.Statements |> Seq.cast), elseFlow)
    | :? TernaryConditionalExpressionSyntax as c -> If (ofNode c.Condition, ofNode c.WhenTrue, Else (ofNode c.WhenFalse))
    | :? SelectBlockSyntax as s -> Seq (ofNode s.SelectStatement, Nest (all (s.CaseBlocks |> Seq.cast)))
    | _ when loop n -> Nest (children n)
    | :? CatchBlockSyntax -> Nest (children n)
    | _ when logical n -> if not (isNull n.Parent) && n.Parent.Kind () = n.Kind () then children n else Flat (children n)
    | :? LambdaExpressionSyntax -> Deep (children n)
    | :? GoToStatementSyntax -> Flat Leaf
    | _ -> children n

// --- units ----------------------------------------------------------------

let private isUnitNode (n: SyntaxNode) =
    match n with
    | :? AccessorBlockSyntax -> false
    | :? MethodBlockBaseSyntax -> true
    | :? PropertyBlockSyntax -> true
    | :? EventBlockSyntax -> true
    | _ -> false

let private noHelpers (_: SyntaxNode) = false

let private containerOf (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.choose (function
        | :? TypeBlockSyntax as t -> Some t.BlockStatement.Identifier.ValueText
        | _ -> None)
    |> Seq.rev
    |> String.concat "."

/// The statement that declares a unit: its name, modifiers and attributes.
let private header (n: SyntaxNode) : DeclarationStatementSyntax =
    match n with
    | :? MethodBlockBaseSyntax as m -> m.BlockStatement :> DeclarationStatementSyntax
    | :? PropertyBlockSyntax as p -> p.PropertyStatement
    | :? EventBlockSyntax as e -> e.EventStatement
    | _ -> null

let private attributes (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m -> m.AttributeLists |> Seq.collect _.Attributes |> Seq.map (fun a -> attributeNameIn SourceLanguage.VisualBasic (a.Name.ToString ())) |> List.ofSeq
    | _ -> []

let private modifiers (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m -> m.Modifiers |> Seq.map (fun t -> t.ValueText.ToLowerInvariant ()) |> Set.ofSeq
    | _ -> Set.empty

let private inInterface (n: SyntaxNode) = n.Parent :? InterfaceBlockSyntax

/// Members are Public unless they say otherwise.
let private isPrivate (n: SyntaxNode) = (modifiers n).Contains "private"

let private nameAndKind (n: SyntaxNode) =
    match header n with
    | :? MethodStatementSyntax as m -> m.Identifier.ValueText, DefinitionKind.Method
    | :? SubNewStatementSyntax -> "New", DefinitionKind.Constructor
    | :? OperatorStatementSyntax as o -> "Operator " + o.OperatorToken.ValueText, DefinitionKind.Operator
    | :? PropertyStatementSyntax as p when p.Modifiers |> Seq.exists (fun m -> m.IsKind SyntaxKind.DefaultKeyword) -> p.Identifier.ValueText, DefinitionKind.Indexer
    | :? PropertyStatementSyntax as p -> p.Identifier.ValueText, DefinitionKind.Property
    | :? EventStatementSyntax as e -> e.Identifier.ValueText, DefinitionKind.Event
    | _ -> n.Kind().ToString (), DefinitionKind.Member

let private paramCount (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m when not (isNull m.ParameterList) -> m.ParameterList.Parameters.Count
    | _ -> 0

let private pinnedNames = set [ "Main"; "Dispose"; "ToString"; "Equals"; "GetHashCode"; "CompareTo"; "Finalize" ]

let private pinned (n: SyntaxNode) name =
    let ms = modifiers n
    let handlesOrImplements =
        match header n with
        | :? MethodStatementSyntax as m -> not (isNull m.HandlesClause) || not (isNull m.ImplementsClause)
        | :? PropertyStatementSyntax as p -> not (isNull p.ImplementsClause)
        | _ -> false
    let typeHasBase =
        match n.Parent with
        | :? TypeBlockSyntax as t -> t.Inherits.Count > 0 || t.Implements.Count > 0
        | _ -> false
    not (List.isEmpty (attributes n))
    || [ "overrides"; "mustoverride"; "partial" ] |> List.exists ms.Contains
    || handlesOrImplements
    || inInterface n
    || pinnedNames |> Set.exists (sameName SourceLanguage.VisualBasic name)
    || (typeHasBase && not (isPrivate n))

let private lloc (n: SyntaxNode) =
    within noHelpers n
    |> Seq.filter (fun x -> x :? ExecutableStatementSyntax && not (x :? EndBlockStatementSyntax))
    |> Seq.length

/// The token naming a declaration: it names the declaration, it refers to nothing.
let private declaredToken (n: SyntaxNode) =
    match header n with
    | :? MethodStatementSyntax as m -> Some m.Identifier
    | :? PropertyStatementSyntax as p -> Some p.Identifier
    | :? EventStatementSyntax as e -> Some e.Identifier
    | _ -> None

// --- tests ----------------------------------------------------------------

let private argumentText (a: ArgumentSyntax) =
    match a with
    | :? SimpleArgumentSyntax as s ->
        { Name = (if s.IsNamed then Some s.NameColonEquals.Name.Identifier.ValueText else None)
          Text =
            match s.Expression with
            | :? LiteralExpressionSyntax as l -> l.Token.ValueText
            | e -> e.ToString ()
          IsNull = s.Expression.IsKind SyntaxKind.NothingLiteralExpression }
    | _ -> { Name = None; Text = a.ToString (); IsNull = false }

let rec private isLiteral (e: ExpressionSyntax) =
    match e with
    | :? LiteralExpressionSyntax -> true
    | :? ParenthesizedExpressionSyntax as p -> isLiteral p.Expression
    | :? UnaryExpressionSyntax as u ->
        (u.IsKind SyntaxKind.UnaryMinusExpression || u.IsKind SyntaxKind.UnaryPlusExpression) && u.Operand.IsKind SyntaxKind.NumericLiteralExpression
    | _ -> false

/// The project's root namespace isn't in the source, so it isn't in a test's name.
let private tests: RoslynTests.Reader =
    { Language = SourceLanguage.VisualBasic
      Namespace = function :? NamespaceBlockSyntax as ns -> Some (RoslynTests.decoded ns.NamespaceStatement.Name) | _ -> None
      Type =
        function
        | :? TypeBlockSyntax as t ->
            let name = t.BlockStatement.Identifier.ValueText
            match t.BlockStatement.TypeParameterList with
            | null -> Some name
            | ps -> Some $"{name}`{ps.Parameters.Count}"
        | _ -> None
      Attributes =
        fun n ->
            let lists =
                match n with
                | :? TypeBlockSyntax as t -> t.BlockStatement.AttributeLists :> AttributeListSyntax seq
                | _ ->
                    match header n with
                    | :? MethodBaseSyntax as m -> m.AttributeLists
                    | _ -> Seq.empty
            [ for a in lists |> Seq.collect _.Attributes ->
                  attributeNameIn SourceLanguage.VisualBasic (a.Name.ToString ()), (match a.ArgumentList with null -> [] | l -> [ for x in l.Arguments -> argumentText x ]) ]
      Invoked =
        function
        | :? InvocationExpressionSyntax as i when not (isNull i.Expression) ->
            let name =
                match i.Expression with
                | :? MemberAccessExpressionSyntax as m -> m.Name.Identifier.ValueText
                | :? SimpleNameSyntax as s -> s.Identifier.ValueText
                | _ -> ""
            Some (i.Expression :> SyntaxNode, name)
        | _ -> None
      Arguments =
        function
        | :? InvocationExpressionSyntax as i when not (isNull i.ArgumentList) ->
            [ for a in i.ArgumentList.Arguments ->
                  { Text = a.ToString ()
                    Literal =
                      match a with
                      | :? SimpleArgumentSyntax as s -> not s.IsNamed && isLiteral s.Expression
                      | _ -> false } ]
        | _ -> []
      Local = fun _ -> None
      Identifier = fun t -> t.IsKind SyntaxKind.IdentifierToken
      Empty =
        function
        | :? MethodBlockBaseSyntax as m -> m.Statements.Count = 0
        | _ -> false
      Extends =
        fun parent child ->
            match parent with
            | :? MemberAccessExpressionSyntax as m -> obj.ReferenceEquals (m.Expression, child)
            | :? InvocationExpressionSyntax as i -> obj.ReferenceEquals (i.Expression, child)
            | :? AwaitExpressionSyntax -> true
            | _ -> false }

/// The tokens of a definition's statements, its opening and closing lines aside.
let private bodyCode (n: SyntaxNode) =
    let statements (block: MethodBlockBaseSyntax) = block.Statements |> Seq.collect tokensOf
    match n with
    | :? MethodBlockBaseSyntax as m -> statements m
    | :? PropertyBlockSyntax as p -> p.Accessors |> Seq.collect statements
    | :? EventBlockSyntax as e -> e.Accessors |> Seq.collect statements
    | _ -> Seq.empty

/// A name, cast or not, or a path of names from one, from Me and the like or from
/// a type's keyword, by . or ?.
let rec private isPath (e: ExpressionSyntax) =
    match e with
    | :? NameSyntax
    | :? PredefinedTypeSyntax
    | :? InstanceExpressionSyntax -> true
    | :? MemberAccessExpressionSyntax as m -> m.IsKind SyntaxKind.SimpleMemberAccessExpression && (isNull m.Expression || isPath m.Expression)
    | :? ConditionalAccessExpressionSyntax as c -> isPath c.Expression && isPath c.WhenNotNull
    | :? ParenthesizedExpressionSyntax as p -> isPath p.Expression
    | :? CastExpressionSyntax as c -> isPath c.Expression
    | :? PredefinedCastExpressionSyntax as c -> isPath c.Expression
    | _ -> false

/// An argument that computes nothing: ParsedUnit.Forwards lists them.
let rec private isPlain (e: ExpressionSyntax) =
    LargeStack.guard ()
    match e with
    | :? LiteralExpressionSyntax
    | :? GetTypeExpressionSyntax
    | :? NameOfExpressionSyntax -> true
    | :? InterpolatedStringExpressionSyntax as i -> i.Contents |> Seq.forall (fun c -> c :? InterpolatedStringTextSyntax)
    | :? CastExpressionSyntax as c -> isPlain c.Expression
    | :? PredefinedCastExpressionSyntax as c -> isPlain c.Expression
    | :? ParenthesizedExpressionSyntax as p -> isPlain p.Expression
    | :? UnaryExpressionSyntax as u ->
        u.IsKind SyntaxKind.UnaryMinusExpression && u.Operand :? LiteralExpressionSyntax
        || u.IsKind SyntaxKind.AddressOfExpression && isPath u.Operand
    | :? TupleExpressionSyntax as t -> t.Arguments |> Seq.forall isPlainArgument
    | _ -> isPath e

and private isPlainArgument (a: ArgumentSyntax) =
    match a with
    | :? SimpleArgumentSyntax as s -> isPlain s.Expression
    | :? OmittedArgumentSyntax -> true
    | _ -> false

/// Is n's body one call that passes on what it is given? A local, field or
/// property is indexed, not called.
let private forwards (isLocal: SimpleNameSyntax -> bool) (values: HashSet<string>) (n: SyntaxNode) =
    let isMethod (e: ExpressionSyntax) =
        match e with
        | :? SimpleNameSyntax as s -> not (isLocal s || values.Contains s.Identifier.ValueText)
        | :? MemberAccessExpressionSyntax as m -> not (values.Contains m.Name.Identifier.ValueText)
        | _ -> false
    let rec isCall (e: ExpressionSyntax) =
        match e with
        | :? ParenthesizedExpressionSyntax as p -> isCall p.Expression
        | :? CastExpressionSyntax as c -> isCall c.Expression
        | :? PredefinedCastExpressionSyntax as c -> isCall c.Expression
        | :? AwaitExpressionSyntax as a -> isCall a.Expression
        | :? ConditionalAccessExpressionSyntax as c -> isPath c.Expression && isCall c.WhenNotNull
        | :? InvocationExpressionSyntax as call ->
            isMethod call.Expression && isPath call.Expression && (isNull call.ArgumentList || call.ArgumentList.Arguments |> Seq.forall isPlainArgument)
        | _ -> false
    let leaves (s: StatementSyntax) =
        match s with
        | :? ExitStatementSyntax -> true
        | :? ReturnStatementSyntax as r -> isNull r.Expression
        | _ -> false
    let isForwarding (statements: SyntaxList<StatementSyntax>) =
        match List.ofSeq statements with
        | first :: rest when rest.Length <= 1 && List.forall leaves rest ->
            match first with
            | :? ReturnStatementSyntax as r -> not (isNull r.Expression) && isCall r.Expression
            | :? ExpressionStatementSyntax as e -> isCall e.Expression
            | :? CallStatementSyntax as c -> isCall c.Invocation
            | _ -> false
        | _ -> false
    match n with
    | :? MethodBlockBaseSyntax as m -> isForwarding m.Statements
    | :? PropertyBlockSyntax as p when p.Accessors.Count = 1 -> isForwarding p.Accessors[0].Statements
    | _ -> false

// --- terms ----------------------------------------------------------------

/// A method of the file as a call reads it: how many arguments it takes, and
/// its ByRef parameters' positions and names, lowered.
type private Overload = { Required: int; Total: int; ByRef: Set<int * string> }

/// The methods of a file, by their lowered name, each overload apart. VB marks
/// ByRef only where a method is declared.
type private ByRefs = Map<string, Overload list>

let private byRefs (nodes: SyntaxNode list) : ByRefs =
    nodes
    |> List.collect (fun n ->
        let name =
            match n with
            | :? MethodStatementSyntax as m -> m.Identifier.ValueText
            | :? DeclareStatementSyntax as d -> d.Identifier.ValueText
            | _ -> ""
        match n with
        | :? MethodBaseSyntax as m when name <> "" ->
            let ps = if isNull m.ParameterList then [] else List.ofSeq m.ParameterList.Parameters
            let has kind (p: ParameterSyntax) = p.Modifiers |> Seq.exists (fun t -> t.IsKind kind)
            let byRef =
                ps
                |> List.indexed
                |> List.filter (snd >> has SyntaxKind.ByRefKeyword)
                |> List.map (fun (i, p) -> i, lower p.Identifier.Identifier.ValueText)
                |> Set.ofList
            let total = if ps |> List.exists (has SyntaxKind.ParamArrayKeyword) then System.Int32.MaxValue else ps.Length
            let required (p: ParameterSyntax) = not (has SyntaxKind.OptionalKeyword p || has SyntaxKind.ParamArrayKeyword p)
            [ lower name, { Required = ps |> List.filter required |> List.length; Total = total; ByRef = byRef } ]
        | _ -> [])
    |> List.groupBy fst
    |> List.map (fun (name, os) -> name, List.map snd os)
    |> Map.ofList

/// Does a, the last argument of a Try method declared elsewhere, look like
/// its out value: a ByRef parameter of the enclosing method, or a local
/// declared bare or with a literal and not read before the call?
let private outShaped (call: InvocationExpressionSyntax) (a: SimpleArgumentSyntax) =
    match a.Expression with
    | :? IdentifierNameSyntax as id ->
        let name = lower id.Identifier.ValueText
        let named (i: SyntaxToken) = lower i.ValueText = name
        let header (n: SyntaxNode) : MethodBaseSyntax option =
            match n with
            | :? MethodBlockBaseSyntax as m -> Some m.BlockStatement
            | :? LambdaExpressionSyntax as l -> Some l.SubOrFunctionHeader
            | _ -> None
        match call.Ancestors () |> Seq.tryPick (fun n -> header n |> Option.map (fun h -> n, h)) with
        | None -> false
        | Some (scope, header) ->
            let parameter =
                not (isNull header.ParameterList)
                && header.ParameterList.Parameters
                   |> Seq.exists (fun p -> named p.Identifier.Identifier && p.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.ByRefKeyword))
            let declared =
                scope.DescendantNodes ()
                |> Seq.tryPick (function
                    | :? VariableDeclaratorSyntax as d when d.Names |> Seq.exists (fun n -> named n.Identifier) && d.SpanStart < call.SpanStart -> Some d
                    | _ -> None)
            match declared with
            | Some d ->
                let fresh = isNull d.Initializer || d.Initializer.Value :? LiteralExpressionSyntax
                let readBefore =
                    scope.DescendantNodes ()
                    |> Seq.exists (function
                        | :? IdentifierNameSyntax as other -> other.SpanStart > d.Span.End && other.SpanStart < call.SpanStart && named other.Identifier
                        | _ -> false)
                fresh && not readBefore
            | None -> parameter
    | _ -> false

/// Is a in parentheses of its own, as n in TryParse(s, (n))? VB passes such an
/// argument a copy, so the call can't write to it, whatever the parameter.
let passedACopy (a: ArgumentSyntax) =
    match a with
    | :? SimpleArgumentSyntax as s -> s.Expression :? ParenthesizedExpressionSyntax
    | _ -> false

/// Can the call write to a, as far as the file tells? So it does when the
/// method it calls in the file, of an overload that takes as many arguments,
/// takes it ByRef; or, for a Try method declared elsewhere, when a has the
/// shape of TryParse's result.
let private guessWrittenTo (refs: ByRefs) (a: SimpleArgumentSyntax) =
    match a.Parent.Parent with
    | _ when passedACopy a -> false
    | :? MidExpressionSyntax -> true
    | :? InvocationExpressionSyntax as call ->
        let name =
            match call.Expression with
            | :? MemberAccessExpressionSyntax as m -> lower m.Name.Identifier.ValueText
            | :? SimpleNameSyntax as s -> lower s.Identifier.ValueText
            | _ -> ""
        let arguments = call.ArgumentList.Arguments
        match refs.TryFind name with
        | None ->
            name.StartsWith ("try", System.StringComparison.Ordinal) && arguments.Count >= 2
            && obj.ReferenceEquals (a, arguments.Last ()) && outShaped call a
        | Some overloads ->
            overloads
            |> List.filter (fun o -> o.Required <= arguments.Count && arguments.Count <= o.Total)
            |> List.exists (fun o ->
                if a.IsNamed then o.ByRef |> Set.exists (fun (_, p) -> p = lower a.NameColonEquals.Name.Identifier.ValueText)
                else o.ByRef |> Set.exists (fun (i, _) -> i < arguments.Count && obj.ReferenceEquals (arguments[i], a)))
    | _ -> false

let private place (n: SyntaxNode) = startLine n, startColumn n

/// What the file declares and what its project's type check settled.
type private Calls = { Declared: ByRefs; Resolved: Resolved }

let private writtenTo (calls: Calls) (a: SimpleArgumentSyntax) =
    calls.Resolved |> Resolved.about ByRefArgument (place a) (fun () -> guessWrittenTo calls.Declared a)

/// The arguments of the calls and constructions in root, where each starts,
/// and whether syntax takes the call to write to it.
let byRefGuesses (root: SyntaxNode) =
    let refs = byRefs (List.ofSeq (root.DescendantNodes ()))
    [ for n in root.DescendantNodes () do
          match n with
          | :? SimpleArgumentSyntax as a when (a.Parent.Parent :? InvocationExpressionSyntax || a.Parent.Parent :? ObjectCreationExpressionSyntax) ->
              place a, guessWrittenTo refs a
          | _ -> () ]

let private isConstant (d: LocalDeclarationStatementSyntax) = d.Modifiers |> Seq.exists (fun m -> m.IsKind SyntaxKind.ConstKeyword)

/// Could a parameter stand where e stands: is it a value, not a name, a type,
/// a constant, something written to or a statement? A variable x can in x(i),
/// an element of it.
let private valuePosition (calls: Calls) (isLocal: SyntaxNode -> bool) (e: SyntaxNode) =
    let isnt (other: SyntaxNode) = not (obj.ReferenceEquals (other, e))
    match e with
    | :? PredefinedTypeSyntax
    | :? ArrayTypeSyntax
    | :? NullableTypeSyntax
    | :? QualifiedNameSyntax
    | :? GlobalNameSyntax
    | :? GenericNameSyntax
    | :? MyBaseExpressionSyntax
    | :? MyClassExpressionSyntax -> false
    | :? XmlNodeSyntax when (e.Parent :? XmlNodeSyntax || e.Parent :? XmlMemberAccessExpressionSyntax) -> false
    | :? ExpressionSyntax as x when not (SyntaxFacts.IsInNamespaceOrTypeContext x) ->
        match e.Parent with
        | :? MemberAccessExpressionSyntax as m -> isnt m.Name
        | :? XmlMemberAccessExpressionSyntax as m -> isnt m.Name
        | :? ConditionalAccessExpressionSyntax as c -> isnt c.WhenNotNull
        | :? InvocationExpressionSyntax as i -> isnt i.Expression || isLocal e
        | :? AssignmentStatementSyntax as a -> isnt a.Left
        | :? SimpleArgumentSyntax as a -> not (writtenTo calls a)
        | :? ForStatementSyntax as f -> isnt f.ControlVariable
        | :? ForEachStatementSyntax as f -> isnt f.ControlVariable
        | :? RedimClauseSyntax as r -> isnt r.Expression
        | :? AddRemoveHandlerStatementSyntax as h -> isnt h.EventExpression
        | :? NamedFieldInitializerSyntax as f -> isnt f.Name
        | :? EqualsValueSyntax as v ->
            match v.Parent.Parent with
            | :? LocalDeclarationStatementSyntax as d -> not (isConstant d)
            | _ -> true
        // left unnamed beside others, it names its variable
        | :? ExpressionRangeVariableSyntax as r -> not (isNull r.NameEquals) || (r.Parent.ChildNodes () |> Seq.truncate 2 |> Seq.length) = 1
        | :? ExpressionStatementSyntax
        | :? CallStatementSyntax
        | :? NextStatementSyntax
        | :? EraseStatementSyntax
        | :? RaiseEventStatementSyntax
        | :? CatchStatementSyntax
        | :? NameOfExpressionSyntax
        | :? NameColonEqualsSyntax
        | :? VariableNameEqualsSyntax
        | :? InferredFieldInitializerSyntax
        | :? AsNewClauseSyntax
        | :? ObjectCollectionInitializerSyntax
        | :? QualifiedNameSyntax -> false
        | :? CollectionInitializerSyntax -> not (e :? CollectionInitializerSyntax)
        | p -> not (p.IsKind SyntaxKind.AddressOfExpression)
    | _ -> false

/// Is n a name other code gives the member it stands for, never a local?
let private memberName (n: SyntaxNode) =
    match n.Parent with
    | :? MemberAccessExpressionSyntax as m -> obj.ReferenceEquals (m.Name, n)
    | :? NamedFieldInitializerSyntax as f -> obj.ReferenceEquals (f.Name, n)
    | :? RaiseEventStatementSyntax
    | :? NameColonEqualsSyntax
    | :? QualifiedNameSyntax -> true
    | _ -> false

/// Does n only make sense where it is, as a jump does?
let private isJump (n: SyntaxNode) =
    match n with
    | :? ReturnStatementSyntax
    | :? ExitStatementSyntax
    | :? ContinueStatementSyntax
    | :? GoToStatementSyntax
    | :? LabelStatementSyntax
    | :? YieldStatementSyntax
    | :? ResumeStatementSyntax
    | :? OnErrorGoToStatementSyntax
    | :? OnErrorResumeNextStatementSyntax -> true
    // a Static local keeps its value only where it is
    | :? LocalDeclarationStatementSyntax as d -> d.Modifiers |> Seq.exists (fun m -> m.IsKind SyntaxKind.StaticKeyword)
    | _ -> false

/// A block's opening line, such as If c Then, and syntax as slight.
let private isWrapper (n: SyntaxNode) =
    match n with
    | :? ExpressionStatementSyntax
    | :? ArgumentListSyntax
    | :? SimpleArgumentSyntax
    | :? EqualsValueSyntax
    | :? ElseBlockSyntax
    | :? SingleLineElseClauseSyntax -> true
    | :? StatementSyntax -> not (n :? ExecutableStatementSyntax)
    | _ -> false

/// Nodes the locals declared beside their statements end with, as a loop's
/// variable and a lambda's parameters do. A block's own end with its made-up node.
let private isScope (n: SyntaxNode) =
    match n with
    | :? ForOrForEachBlockSyntax
    | :? UsingBlockSyntax
    | :? CatchBlockSyntax
    | :? LambdaExpressionSyntax
    | :? QueryExpressionSyntax -> true
    | _ -> false

/// A token's word in its node's label, if it says something: keywords and
/// names in one case, as VB reads them.
let private word (t: SyntaxToken) =
    let k = t.Kind ()
    if t.Span.Length = 0 || ignoredTokens.Contains k || SyntaxFacts.IsPunctuation k then None
    elif k = SyntaxKind.ThenKeyword || k = SyntaxKind.ByValKeyword then None
    elif k = SyntaxKind.IdentifierToken then Some (lower t.ValueText)
    elif stringKinds.Contains k || k = SyntaxKind.CharacterLiteralToken then Some t.ValueText
    elif SyntaxFacts.IsKeywordKind k || literalKinds.Contains k then Some (lower t.Text)
    else Some t.ValueText

/// The bodies of a definition: its statements, or its accessors'.
let private bodies (n: SyntaxNode) =
    match n with
    | :? MethodBlockBaseSyntax as m -> [ m.Statements ]
    | :? PropertyBlockSyntax as p -> [ for a in p.Accessors -> a.Statements ]
    | :? EventBlockSyntax as e -> [ for a in e.Accessors -> a.Statements ]
    | _ -> []

/// The name a definition's code gives its result by, as in Total = 0, if it has one.
let private resultName (n: SyntaxNode) =
    match header n with
    | :? MethodStatementSyntax as m when m.IsKind SyntaxKind.FunctionStatement -> Some (lower m.Identifier.ValueText)
    | :? PropertyStatementSyntax as p -> Some (lower p.Identifier.ValueText)
    | _ -> None

/// A kind as termOf names it, apart from C#'s.
let private kindText (kind: SyntaxKind) = "vb:" + string kind

/// A node's label as termOf makes it: its kind and the keywords it holds.
let private labelled (kind: SyntaxKind) (keywords: SyntaxKind list) =
    let words = keywords |> List.map (SyntaxFacts.GetText >> lower)
    Terms.label (String.concat " " (kindText kind :: words))

let private spelled (kind: SyntaxKind) = labelled kind []

/// Is the expression a Boolean, never Nothing, by its syntax alone? A comparison
/// isn't: with a nullable operand it can be Nothing. Each answer is kept in
/// known, so that a chain of Nots is read once, not once for each Not.
let rec private boolean (known: System.Collections.Generic.Dictionary<ExpressionSyntax, bool>) (e: ExpressionSyntax) =
    LargeStack.guard ()
    match known.TryGetValue e with
    | true, b -> b
    | _ ->
        let b =
            match e with
            | :? ParenthesizedExpressionSyntax as p -> boolean known p.Expression
            | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AndAlsoExpression || b.IsKind SyntaxKind.OrElseExpression ->
                boolean known b.Left && boolean known b.Right
            | :? UnaryExpressionSyntax as u when u.IsKind SyntaxKind.NotExpression -> boolean known u.Operand
            | _ ->
                match e.Kind () with
                | SyntaxKind.IsExpression
                | SyntaxKind.IsNotExpression
                | SyntaxKind.TypeOfIsExpression
                | SyntaxKind.TypeOfIsNotExpression
                | SyntaxKind.TrueLiteralExpression
                | SyntaxKind.FalseLiteralExpression -> true
                | _ -> false
        known[e] <- b
        b

let rec private unparenthesized (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> unparenthesized p.Expression
    | _ -> e

/// A Not the rewrites may read as a logical one: of a Boolean, or of = or <>,
/// which Not (a = b) as a <> b keeps right when either is Nothing. Any other
/// Not may be bitwise, or of Nothing, so If Not c Then A Else B isn't If c Then B Else A.
let private logicalNot known (n: SyntaxNode) =
    match n with
    | :? UnaryExpressionSyntax as u when u.IsKind SyntaxKind.NotExpression ->
        let operand = unparenthesized u.Operand
        boolean known operand || operand.IsKind SyntaxKind.EqualsExpression || operand.IsKind SyntaxKind.NotEqualsExpression
    | _ -> false

let private logicalMark = " logical"

let private rewrites =
    let node kind keywords kids = Canonical.Node (labelled kind keywords, kids)
    let slot = Canonical.Slot
    let isNot = labelled SyntaxKind.IsNotExpression [ SyntaxKind.IsNotKeyword ]
    let is = labelled SyntaxKind.IsExpression [ SyntaxKind.IsKeyword ]
    let notText = Terms.labelText (labelled SyntaxKind.NotExpression [ SyntaxKind.NotKeyword ])
    let negation = Canonical.Node (Terms.label (notText + logicalMark), [ slot Canonical.Role.Operand ])
    let ifElse block keywords condition elseClause =
        node block keywords [ condition; slot Canonical.Role.Then; elseClause [ slot Canonical.Role.Else ] ]
    Canonical.rewrites
        { Flipped =
            [ spelled SyntaxKind.GreaterThanExpression, spelled SyntaxKind.LessThanExpression
              spelled SyntaxKind.GreaterThanOrEqualExpression, spelled SyntaxKind.LessThanOrEqualExpression ]
          Negations = [ spelled SyntaxKind.EqualsExpression, spelled SyntaxKind.NotEqualsExpression; is, isNot ]
          Not = [ negation ]
          Null = labelled SyntaxKind.NothingLiteralExpression [ SyntaxKind.NothingKeyword ]
          IsNull = { Comparison = is; Spellings = [] }
          IsNotNull = { Comparison = isNot; Spellings = [] }
          Compound =
            Some
                { Assign = spelled SyntaxKind.SimpleAssignmentStatement
                  Operators =
                    [ SyntaxKind.AddExpression, SyntaxKind.AddAssignmentStatement
                      SyntaxKind.SubtractExpression, SyntaxKind.SubtractAssignmentStatement
                      SyntaxKind.MultiplyExpression, SyntaxKind.MultiplyAssignmentStatement
                      SyntaxKind.DivideExpression, SyntaxKind.DivideAssignmentStatement
                      SyntaxKind.IntegerDivideExpression, SyntaxKind.IntegerDivideAssignmentStatement
                      SyntaxKind.ExponentiateExpression, SyntaxKind.ExponentiateAssignmentStatement
                      SyntaxKind.LeftShiftExpression, SyntaxKind.LeftShiftAssignmentStatement
                      SyntaxKind.RightShiftExpression, SyntaxKind.RightShiftAssignmentStatement
                      SyntaxKind.ConcatenateExpression, SyntaxKind.ConcatenateAssignmentStatement ]
                    |> List.map (fun (operator, compound) -> spelled operator, spelled compound)
                  Initializers = []
                  // a(i) is an element or a call: an InvocationExpression may run code
                  Plain =
                    [ SyntaxKind.IdentifierName
                      SyntaxKind.SimpleMemberAccessExpression
                      SyntaxKind.MeExpression
                      SyntaxKind.MyBaseExpression
                      SyntaxKind.MyClassExpression ]
                    |> List.map kindText }
          Ifs =
            [ ifElse
                  SyntaxKind.MultiLineIfBlock
                  []
                  (node SyntaxKind.IfStatement [ SyntaxKind.IfKeyword ] [ slot Canonical.Role.Condition ])
                  (node SyntaxKind.ElseBlock [] << List.append [ node SyntaxKind.ElseStatement [ SyntaxKind.ElseKeyword ] [] ])
              ifElse
                  SyntaxKind.SingleLineIfStatement
                  [ SyntaxKind.IfKeyword ]
                  (slot Canonical.Role.Condition)
                  (node SyntaxKind.SingleLineElseClause [ SyntaxKind.ElseKeyword ]) ]
          // a <> b isn't: with either Nothing, neither it nor a = b holds
          Complements = [ isNot, is ] }

// --- acts -----------------------------------------------------------------

/// What each kind of node does wherever it stands. actsOf reads some closer;
/// a kind neither knows is Unknown.
let private kindActs =
    let nothing =
        [ // statements, blocks and their parts, which only order the code in them
          SyntaxKind.EmptyStatement; SyntaxKind.ExpressionStatement; SyntaxKind.CallStatement; SyntaxKind.LocalDeclarationStatement
          SyntaxKind.SingleLineIfStatement; SyntaxKind.SingleLineElseClause; SyntaxKind.MultiLineIfBlock; SyntaxKind.IfStatement
          SyntaxKind.ElseIfBlock; SyntaxKind.ElseIfStatement; SyntaxKind.ElseBlock; SyntaxKind.ElseStatement
          SyntaxKind.TryBlock; SyntaxKind.TryStatement; SyntaxKind.CatchBlock; SyntaxKind.CatchStatement; SyntaxKind.CatchFilterClause
          SyntaxKind.FinallyBlock; SyntaxKind.FinallyStatement
          SyntaxKind.SelectBlock; SyntaxKind.SelectStatement; SyntaxKind.CaseBlock; SyntaxKind.CaseElseBlock; SyntaxKind.CaseStatement
          SyntaxKind.CaseElseStatement; SyntaxKind.ElseCaseClause
          SyntaxKind.WhileBlock; SyntaxKind.WhileStatement; SyntaxKind.SimpleDoLoopBlock; SyntaxKind.DoWhileLoopBlock
          SyntaxKind.DoUntilLoopBlock; SyntaxKind.DoLoopWhileBlock; SyntaxKind.DoLoopUntilBlock; SyntaxKind.SimpleDoStatement
          SyntaxKind.DoWhileStatement; SyntaxKind.DoUntilStatement; SyntaxKind.SimpleLoopStatement; SyntaxKind.LoopWhileStatement
          SyntaxKind.LoopUntilStatement; SyntaxKind.WhileClause; SyntaxKind.UntilClause
          SyntaxKind.ForBlock; SyntaxKind.ForEachBlock; SyntaxKind.NextStatement
          SyntaxKind.UsingBlock; SyntaxKind.SyncLockBlock; SyntaxKind.WithBlock; SyntaxKind.WithStatement
          SyntaxKind.RedimClause; SyntaxKind.EraseStatement; SyntaxKind.MidExpression
          // labels, which their statements land on or jump to
          SyntaxKind.IdentifierLabel; SyntaxKind.NumericLabel; SyntaxKind.NextLabel
          // declarations and arguments, which only name or pass values
          SyntaxKind.VariableDeclarator; SyntaxKind.ModifiedIdentifier; SyntaxKind.EqualsValue; SyntaxKind.SimpleAsClause
          SyntaxKind.AsNewClause; SyntaxKind.ArgumentList; SyntaxKind.SimpleArgument; SyntaxKind.OmittedArgument; SyntaxKind.RangeArgument
          SyntaxKind.NameColonEquals; SyntaxKind.ArrayRankSpecifier; SyntaxKind.ParameterList; SyntaxKind.Parameter
          SyntaxKind.SubLambdaHeader; SyntaxKind.FunctionLambdaHeader
          // types
          SyntaxKind.PredefinedType; SyntaxKind.ArrayType; SyntaxKind.NullableType; SyntaxKind.TupleType; SyntaxKind.TypedTupleElement
          SyntaxKind.NamedTupleElement; SyntaxKind.TypeArgumentList; SyntaxKind.GlobalName
          // values the language makes without calling user code
          SyntaxKind.ParenthesizedExpression; SyntaxKind.TupleExpression; SyntaxKind.CharacterLiteralExpression
          SyntaxKind.TrueLiteralExpression; SyntaxKind.FalseLiteralExpression; SyntaxKind.NumericLiteralExpression
          SyntaxKind.DateLiteralExpression; SyntaxKind.StringLiteralExpression; SyntaxKind.NothingLiteralExpression
          SyntaxKind.GetTypeExpression; SyntaxKind.TypeOfIsExpression; SyntaxKind.TypeOfIsNotExpression; SyntaxKind.IsExpression
          SyntaxKind.IsNotExpression; SyntaxKind.TryCastExpression; SyntaxKind.TernaryConditionalExpression
          SyntaxKind.BinaryConditionalExpression; SyntaxKind.AddressOfExpression
          SyntaxKind.AnonymousObjectCreationExpression; SyntaxKind.ObjectMemberInitializer; SyntaxKind.InferredFieldInitializer
          SyntaxKind.CollectionInitializer
          // a query's parts: the query runs them
          SyntaxKind.FromClause; SyntaxKind.LetClause; SyntaxKind.AggregateClause; SyntaxKind.DistinctClause; SyntaxKind.WhereClause
          SyntaxKind.SkipWhileClause; SyntaxKind.TakeWhileClause; SyntaxKind.SkipClause; SyntaxKind.TakeClause; SyntaxKind.GroupByClause
          SyntaxKind.SimpleJoinClause; SyntaxKind.GroupJoinClause; SyntaxKind.JoinCondition; SyntaxKind.OrderByClause
          SyntaxKind.AscendingOrdering; SyntaxKind.DescendingOrdering; SyntaxKind.SelectClause; SyntaxKind.CollectionRangeVariable
          SyntaxKind.ExpressionRangeVariable; SyntaxKind.AggregationRangeVariable; SyntaxKind.VariableNameEquals
          SyntaxKind.FunctionAggregation; SyntaxKind.GroupAggregation ]
    let doing =
        [ [ Assumes Assumption.Getter ],
          [ SyntaxKind.IdentifierName; SyntaxKind.GenericName; SyntaxKind.QualifiedName; SyntaxKind.SimpleMemberAccessExpression
            SyntaxKind.DictionaryAccessExpression ]
          [ Assumes Assumption.Setter ],
          [ SyntaxKind.SimpleAssignmentStatement; SyntaxKind.AddHandlerStatement; SyntaxKind.RemoveHandlerStatement; SyntaxKind.NamedFieldInitializer ]
          [ Assumes Assumption.Operator ],
          [ SyntaxKind.AddAssignmentStatement; SyntaxKind.SubtractAssignmentStatement; SyntaxKind.MultiplyAssignmentStatement
            SyntaxKind.DivideAssignmentStatement; SyntaxKind.IntegerDivideAssignmentStatement; SyntaxKind.ExponentiateAssignmentStatement
            SyntaxKind.LeftShiftAssignmentStatement; SyntaxKind.RightShiftAssignmentStatement; SyntaxKind.ConcatenateAssignmentStatement
            SyntaxKind.AddExpression; SyntaxKind.SubtractExpression; SyntaxKind.MultiplyExpression; SyntaxKind.DivideExpression
            SyntaxKind.IntegerDivideExpression; SyntaxKind.ExponentiateExpression; SyntaxKind.LeftShiftExpression; SyntaxKind.RightShiftExpression
            SyntaxKind.ConcatenateExpression; SyntaxKind.ModuloExpression; SyntaxKind.EqualsExpression; SyntaxKind.NotEqualsExpression
            SyntaxKind.LessThanExpression; SyntaxKind.LessThanOrEqualExpression; SyntaxKind.GreaterThanOrEqualExpression
            SyntaxKind.GreaterThanExpression; SyntaxKind.LikeExpression; SyntaxKind.OrExpression; SyntaxKind.ExclusiveOrExpression
            SyntaxKind.AndExpression; SyntaxKind.OrElseExpression; SyntaxKind.AndAlsoExpression; SyntaxKind.UnaryPlusExpression
            SyntaxKind.UnaryMinusExpression; SyntaxKind.NotExpression; SyntaxKind.ForStatement; SyntaxKind.ForStepClause
            SyntaxKind.SimpleCaseClause; SyntaxKind.RangeCaseClause; SyntaxKind.CaseEqualsClause; SyntaxKind.CaseNotEqualsClause
            SyntaxKind.CaseLessThanClause; SyntaxKind.CaseLessThanOrEqualClause; SyntaxKind.CaseGreaterThanOrEqualClause
            SyntaxKind.CaseGreaterThanClause ]
          [ Assumes Assumption.Conversion ],
          [ SyntaxKind.CTypeExpression; SyntaxKind.DirectCastExpression; SyntaxKind.PredefinedCastExpression
            SyntaxKind.InterpolatedStringExpression; SyntaxKind.InterpolatedStringText; SyntaxKind.Interpolation
            SyntaxKind.InterpolationAlignmentClause; SyntaxKind.InterpolationFormatClause ]
          [ Runs ],
          [ SyntaxKind.ObjectCreationExpression; SyntaxKind.ObjectCollectionInitializer; SyntaxKind.ForEachStatement; SyntaxKind.UsingStatement
            SyntaxKind.SyncLockStatement ]
          [ Runs; Suspends ], [ SyntaxKind.AwaitExpression ]
          [ Runs; Suspends; Jumps ], [ SyntaxKind.YieldStatement ]
          [ Calls OfInstance ], [ SyntaxKind.RaiseEventStatement ]
          // a size may be negative, and Mid's start too
          [ Checks ], [ SyntaxKind.ReDimStatement; SyntaxKind.ReDimPreserveStatement; SyntaxKind.ArrayCreationExpression; SyntaxKind.MidAssignmentStatement ]
          [ Defers ],
          [ SyntaxKind.SingleLineFunctionLambdaExpression; SyntaxKind.SingleLineSubLambdaExpression
            SyntaxKind.MultiLineFunctionLambdaExpression; SyntaxKind.MultiLineSubLambdaExpression ]
          [ Jumps ],
          [ SyntaxKind.ReturnStatement; SyntaxKind.GoToStatement; SyntaxKind.ExitDoStatement; SyntaxKind.ExitForStatement
            SyntaxKind.ExitSubStatement; SyntaxKind.ExitFunctionStatement; SyntaxKind.ExitOperatorStatement; SyntaxKind.ExitPropertyStatement
            SyntaxKind.ExitTryStatement; SyntaxKind.ExitSelectStatement; SyntaxKind.ExitWhileStatement; SyntaxKind.ContinueWhileStatement
            SyntaxKind.ContinueDoStatement; SyntaxKind.ContinueForStatement; SyntaxKind.ResumeStatement; SyntaxKind.ResumeLabelStatement
            SyntaxKind.ResumeNextStatement; SyntaxKind.OnErrorGoToZeroStatement; SyntaxKind.OnErrorGoToMinusOneStatement
            SyntaxKind.OnErrorGoToLabelStatement; SyntaxKind.OnErrorResumeNextStatement ]
          [ Throws ], [ SyntaxKind.StopStatement; SyntaxKind.EndStatement; SyntaxKind.ErrorStatement; SyntaxKind.ThrowStatement ]
          [ Lands ], [ SyntaxKind.LabelStatement ]
          [ Quotes ], [ SyntaxKind.NameOfExpression ] ]
    dict
        [ for k in nothing -> k, []
          for acts, kinds in doing do
              for k in kinds -> k, acts ]

/// Kinds actsOf reads closer, wherever they stand.
let private readCloser =
    set [ SyntaxKind.InvocationExpression; SyntaxKind.QueryExpression; SyntaxKind.ConditionalAccessExpression
          SyntaxKind.MeExpression; SyntaxKind.MyBaseExpression; SyntaxKind.MyClassExpression ]

/// Is it told what nodes of a kind do? Any other may do anything.
let knowsKind kind = kindActs.ContainsKey kind || readCloser.Contains kind

/// Methods that run a delegate.
let private delegateCalls = HashSet<string> ([ "Invoke"; "DynamicInvoke"; "BeginInvoke" ], System.StringComparer.OrdinalIgnoreCase)

/// How VB writes the paths that names start.
let private paths: Paths =
    { TypeAround = fun n -> n.Ancestors () |> Seq.tryPick (function :? TypeBlockSyntax as t -> Some (t.BlockStatement :> SyntaxNode) | _ -> None)
      // on the line that ends the type its members are in scope, and no member's locals
      Inside = function :? TypeStatementSyntax as t -> Some (t.Parent :?> TypeBlockSyntax).EndBlockStatement.SpanStart | _ -> None
      IsRoot = fun n -> n :? GlobalNameSyntax
      Next =
        fun n ->
            match n.Parent with
            | :? MemberAccessExpressionSyntax as m when obj.ReferenceEquals (m.Expression, n) -> Some { Name = m.Name.Identifier.ValueText; Arity = m.Name.Arity; Path = m }
            | _ -> None }

/// What a name after a dot stands for. A shared one has a place of its own,
/// whatever is before the dot.
type private Dotted =
    | DataOf of shared: Outside option
    | MethodOf of shared: Outside option
    /// A type or namespace, which the path leads to.
    | Led of Outside

/// What a name with nothing before it stands for.
type private Bare =
    | Local
    /// The variable of a loop that declares it there.
    | LoopLocal
    | NoLocalBut of Outside
    /// The file alone was asked: a local if its scopes have one of the name there, else this.
    | UnlessLocal of Outside
    /// The compiler had no answer: a local if the file's scopes have one, else maybe a method.
    | Untold

/// What the parentheses after a name or value do.
type private Parentheses =
    /// They may call it.
    | MayCall
    | TakeElement
    /// They give the property its arguments.
    | GiveArguments

/// What is known of the names a file's bodies use.
type private FileNames =
    { /// What a name with nothing before it stands for. A WithEvents field is part of
      /// the instance: code that reaches it may raise an event the instance handles.
      Bare: SimpleNameSyntax -> Bare
      /// What a name after Me stands for: never another type's member, as a bare one may.
      OfMe: SimpleNameSyntax -> Outside
      /// What a path from Global leads to.
      OfGlobal: GlobalNameSyntax -> Outside
      /// What a name after any other dot stands for. None when nothing tells:
      /// it may be a method.
      OfDot: SimpleNameSyntax -> Dotted option
      Parentheses: InvocationExpressionSyntax -> Parentheses }

/// What the file alone tells of its names.
let private fileNames (model: Lazy<SemanticModel>) (nodes: SyntaxNode seq) =
    let named: SyntaxNode -> string -> int -> Named = namedIn paths model
    let withEvents =
        nodes
        |> Seq.choose (function
            | :? FieldDeclarationSyntax as f when f.Modifiers |> Seq.exists (fun m -> m.IsKind SyntaxKind.WithEventsKeyword) -> Some f
            | _ -> None)
        |> Seq.collect _.Declarators
        |> Seq.collect _.Names
        |> Seq.map (fun n -> lower n.Identifier.ValueText)
        |> Set.ofSeq
    let autoProperties =
        nodes
        |> Seq.choose (function
            | :? PropertyStatementSyntax as p when not (p.Parent :? PropertyBlockSyntax) -> Some (lower p.Identifier.ValueText)
            | _ -> None)
        |> Set.ofSeq
    let memberNamed (text: string) =
        // VB keeps the value of either under its name after a _, for code to use too
        let kept = if text.StartsWith '_' then text.Substring 1 else text
        if withEvents.Contains text || withEvents.Contains kept then Instance
        elif autoProperties.Contains kept then Member kept
        else Member text
    let typePlace =
        function
        | OwnType -> Some Instance
        | OtherType full -> Some (Foreign full)
        | Namespace space -> Some (Foreign (space.ToDisplayString ()))
        | Data
        | MaybeMethod -> None
    let ofInstance (name: SimpleNameSyntax) meaning =
        let text = lower name.Identifier.ValueText
        if meaning = Data then memberNamed text else Method text
    let meaningOf (name: SimpleNameSyntax) = named name name.Identifier.ValueText name.Arity
    { Bare =
        fun name ->
            let meaning = meaningOf name
            typePlace meaning |> Option.defaultWith (fun () -> ofInstance name meaning) |> UnlessLocal
      OfMe = fun name -> ofInstance name (meaningOf name)
      OfGlobal =
        fun name ->
            let text = name.GlobalKeyword.ValueText
            named name text 0 |> typePlace |> Option.defaultValue (Foreign text)
      OfDot = fun _ -> None
      Parentheses = fun _ -> MayCall }

/// What the compiler told of a file's names. It alone is asked: the file
/// doesn't know its project's root namespace, and would name a type otherwise.
let private checkedNames (facts: NameFacts) =
    let at (t: SyntaxToken) =
        let { Line = line; Column = column } = token t
        facts.TryFind (struct (line, column))
    let typePlace =
        function
        | OwnScope -> Instance
        | OtherScope full -> Foreign full
    let sharedPlace =
        function
        | AnObject -> None
        | ItsType scope -> Some (typePlace scope)
    let ofInstance (name: SimpleNameSyntax) =
        match at name.Identifier with
        | Some (Value (_, ItsType (OtherScope full))) -> Foreign full
        | Some (Value (text, (AnObject | ItsType OwnScope))) -> Member text
        | Some HandledValue -> Instance
        | Some (Container scope) -> typePlace scope
        | Some (Callable _ | Variable | LoopVariable | Element | PropertyArguments)
        | None -> Method (lower name.Identifier.ValueText)
    { Bare =
        fun name ->
            match at name.Identifier with
            | Some Variable -> Local
            | Some LoopVariable -> LoopLocal
            | Some (Value _ | HandledValue | Callable _ | Container _) -> NoLocalBut (ofInstance name)
            | Some (Element | PropertyArguments)
            | None -> Untold
      OfMe = ofInstance
      OfGlobal = fun name -> Foreign name.GlobalKeyword.ValueText
      OfDot =
        fun name ->
            match at name.Identifier with
            | Some (Value (_, holder)) -> Some (DataOf (sharedPlace holder))
            | Some HandledValue -> Some (DataOf (Some Instance))
            | Some (Callable holder) -> Some (MethodOf (sharedPlace holder))
            | Some (Container scope) -> Some (Led (typePlace scope))
            | Some (Variable | LoopVariable | Element | PropertyArguments)
            | None -> None
      Parentheses =
        fun call ->
            match (if isNull call.ArgumentList then None else at call.ArgumentList.OpenParenToken) with
            | Some Element -> TakeElement
            | Some PropertyArguments -> GiveArguments
            | Some _
            | None -> MayCall }

/// What a With statement keeps for the members its block names by a dot alone:
/// where it starts, the places it may be, and whose code its methods may run.
type private WithTarget = { Start: int; Names: Meaning list; Callee: Callee }

/// What a dot with nothing before it follows on from.
type private Dot =
    | OfNothing
    | OfWith of WithTarget
    /// The value before a ?., but in arguments, where it is what it is around that.
    | OfConditional of around: Dot
    /// The object a New With makes.
    | OfCreated

/// How a node's code uses one of its children, given how the code around the
/// node uses the node. isByRef tells whether an argument may be passed so, and
/// parentheses what those after an expression do.
let private useOf (isByRef: SimpleArgumentSyntax -> bool) (parentheses: InvocationExpressionSyntax -> Parentheses) (used: Use) (n: SyntaxNode) (child: SyntaxNode) =
    let is (x: SyntaxNode) = obj.ReferenceEquals (x, child)
    // a member or element of it is used so
    let through = match used with Assigned | Changed -> Changed | _ -> Computed
    // it may be what the node gives, which is no place of its own
    let given = match used with Changed -> Changed | _ -> Computed
    match n with
    | _ when used = Mentioned -> Mentioned
    | :? NameOfExpressionSyntax
    | :? NameColonEqualsSyntax
    | :? NextStatementSyntax -> Mentioned
    // a method handed on may change its receiver whenever it is called
    | :? MemberAccessExpressionSyntax as m -> if is m.Name then Mentioned elif used = HandedOn then Changed else through
    | :? InvocationExpressionSyntax as i ->
        match parentheses i, used with
        | TakeElement, _ -> if is i.Expression then through else Computed
        // what is assigned may be a property with arguments, whose setter may change the instance
        | GiveArguments, _
        | MayCall, Assigned -> if is i.Expression then used else Computed
        | MayCall, _ -> if is i.Expression then Called else Assigned
    | :? ObjectCreationExpressionSyntax as o -> if is o.ArgumentList then Assigned else Computed
    | :? RaiseEventStatementSyntax as r -> if is r.Name then Mentioned else Assigned
    | :? MidExpressionSyntax -> Assigned
    | :? ArgumentListSyntax as l ->
        match l.Parent with
        | :? MidExpressionSyntax when not (is l.Arguments[0]) -> Computed
        | _ -> used
    | :? SimpleArgumentSyntax as a -> if is a.Expression && (used <> Assigned || isByRef a) then used else Computed
    | :? AssignmentStatementSyntax as a -> if is a.Left then Assigned else Computed
    | :? AddRemoveHandlerStatementSyntax as h -> if is h.EventExpression then Assigned else Computed
    | :? RedimClauseSyntax as r -> if is r.Expression then Assigned else Computed
    | :? EraseStatementSyntax -> Assigned
    | :? ForStatementSyntax as f -> if is f.ControlVariable then Assigned else Computed
    | :? ForEachStatementSyntax as f -> if is f.ControlVariable then Assigned else Computed
    | :? CatchStatementSyntax as c -> if is c.IdentifierName then Assigned else Computed
    | :? NamedFieldInitializerSyntax as f -> if is f.Name then Mentioned else given
    | :? ParenthesizedExpressionSyntax
    | :? CastExpressionSyntax
    | :? PredefinedCastExpressionSyntax -> used
    | :? TernaryConditionalExpressionSyntax as t -> if is t.Condition then Computed else given
    | _ when n.IsKind SyntaxKind.AddressOfExpression -> HandedOn
    | :? BinaryConditionalExpressionSyntax
    | :? TupleExpressionSyntax
    | :? CollectionInitializerSyntax
    | :? AnonymousObjectCreationExpressionSyntax
    | :? ArrayCreationExpressionSyntax
    | :? ObjectMemberInitializerSyntax
    | :? InferredFieldInitializerSyntax -> given
    | _ -> Computed

/// A definition's body as a term: parentheses, Me. and Call seen through,
/// locals as locals in any case, each block's statements under a node of their own.
let private termOf (names: FileNames) (isHidden: string -> SyntaxNode -> bool) (calls: Calls) (locals: Set<string>) (n: SyntaxNode) =
    let b = Terms.Builder ()
    let locals = Set.map lower locals
    let result = resultName n
    let booleans = System.Collections.Generic.Dictionary<ExpressionSyntax, bool> ()
    // what a For without As loops over is declared by it, unless it is here
    let declared =
        n.DescendantNodes ()
        |> Seq.choose (function
            | :? ModifiedIdentifierSyntax as m -> Some (lower m.Identifier.ValueText)
            // a Set without a parameter is given Value
            | :? AccessorStatementSyntax as a when a.IsKind SyntaxKind.SetAccessorStatement && (isNull a.ParameterList || a.ParameterList.Parameters.Count = 0) -> Some "value"
            | _ -> None)
        |> Set.ofSeq
    /// Does a definition's own name mean itself at n, not its result?
    let isMethodHere (n: SyntaxNode) =
        match n.Parent with
        | :? InvocationExpressionSyntax as call -> obj.ReferenceEquals (call.Expression, n)
        | p -> p.IsKind SyntaxKind.AddressOfExpression
    let isLocal (n: SyntaxNode) =
        match n with
        | :? IdentifierNameSyntax as i when not (memberName n) && not (SyntaxFacts.IsInNamespaceOrTypeContext i) ->
            let name = lower i.Identifier.ValueText
            locals.Contains name
            || (Some name = result && not (isMethodHere n))
        | _ -> false
    /// Is a loop's variable of this name declared by the loop, not a local or
    /// field there already? One the file doesn't tell of is taken to be.
    let declaredByLoop (i: IdentifierNameSyntax) =
        let name = lower i.Identifier.ValueText
        not (declared.Contains name || Some name = result)
        && (match names.Bare i with
            // one the file alone doesn't tell of is taken to be the loop's own
            | LoopLocal
            | UnlessLocal (Method _) -> true
            | Local
            | NoLocalBut _
            | UnlessLocal (Instance | Member _ | Foreign _)
            | Untold -> false)
    let declares (i: IdentifierNameSyntax) =
        match i.Parent with
        | :? ForStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, i) && declaredByLoop i
        | :? ForEachStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, i) && declaredByLoop i
        | :? CatchStatementSyntax as c -> obj.ReferenceEquals (c.IdentifierName, i) && not (isNull c.AsClause)
        | _ -> false
    let label (kind: string) = "vb:" + kind
    // the locals that outlive a call, as a field does
    let statics =
        n.DescendantNodes ()
        |> Seq.choose (function
            | :? LocalDeclarationStatementSyntax as d when d.Modifiers |> Seq.exists (fun m -> m.IsKind SyntaxKind.StaticKeyword) -> Some d
            | _ -> None)
        |> Seq.collect _.Declarators
        |> Seq.collect _.Names
        |> Seq.map (fun m -> lower m.Identifier.ValueText)
        |> Set.ofSeq
    // an error may lead from any statement to any other
    let handlesErrors =
        n.DescendantNodes ()
        |> Seq.exists (function
            | :? OnErrorGoToStatementSyntax
            | :? OnErrorResumeNextStatementSyntax
            | :? ResumeStatementSyntax -> true
            | _ -> false)
    /// What a local's name stands for, when it is no local of the body where it stands.
    let notLocal (name: SimpleNameSyntax) =
        let text = lower name.Identifier.ValueText
        let unlessHidden outside = if name :? IdentifierNameSyntax && isHidden text name then None else Some outside
        if statics.Contains text then Some (Member text)
        elif Some text = result && isMethodHere name then Some (Method text)
        else
            match names.Bare name with
            | Local
            | LoopLocal -> None
            | NoLocalBut outside -> Some outside
            | UnlessLocal outside -> unlessHidden outside
            | Untold -> unlessHidden (Method text)
    let isByRef (a: SimpleArgumentSyntax) =
        a.Parent.Parent :? MidExpressionSyntax
        || not (passedACopy a) && calls.Resolved |> Resolved.about ByRefArgument (place a) (fun () -> true)
    let isTyping (name: SimpleNameSyntax) = SyntaxFacts.IsInNamespaceOrTypeContext name
    /// What a name that is no local does where it stands. A method is called
    /// by its name alone, but where it is handed on.
    let naming meaning outside used =
        let named = Names (meaning, used)
        match outside, used with
        | Method _, (Computed | Changed) -> [ named; Calls OfInstance ]
        | (Instance | Member _ | Method _ | Foreign _), _ -> [ Assumes Assumption.Getter; named ]
    /// Does n start with a dot, a ?. or a ! that has nothing before it?
    let leadsWithDot (n: SyntaxNode) =
        match n with
        | :? MemberAccessExpressionSyntax as m -> isNull m.Expression
        | :? XmlMemberAccessExpressionSyntax as m -> isNull m.Base
        | :? ConditionalAccessExpressionSyntax as c -> isNull c.Expression
        | _ -> false
    /// Whose code may a member of what is before its dot run?
    let callee (dot: Dot) (n: SyntaxNode) =
        match n, dot with
        | (:? MemberAccessExpressionSyntax as m), _ when delegateCalls.Contains m.Name.Identifier.ValueText -> OfInstance
        | (:? MemberAccessExpressionSyntax as m), _ when (m.Expression :? MeExpressionSyntax) -> OfInstance
        | _, OfWith target when leadsWithDot n -> target.Callee
        | _ -> OfOperand
    /// What a local before a dot names beside itself: a type of its name, in any
    /// case, whose shared members the dot reaches, as Order.Last does where order is a local.
    let alsoType (name: IdentifierNameSyntax) used =
        match name.Parent with
        | :? MemberAccessExpressionSyntax ->
            match names.Bare name with
            | NoLocalBut (Instance | Foreign _ as place)
            | UnlessLocal (Instance | Foreign _ as place) -> [ Names (Outside place, used) ]
            | NoLocalBut (Member _ | Method _)
            | UnlessLocal (Member _ | Method _)
            | Local
            | LoopLocal
            | Untold -> []
        | _ -> []
    /// What an argument handed on by reference does: what it names may be a method, called for it.
    let lent dot (e: ExpressionSyntax) =
        match e with
        | :? SimpleNameSyntax as name -> (match notLocal name with Some (Method _) -> [ Calls OfInstance ] | _ -> [])
        | :? MemberAccessExpressionSyntax as m when m.IsKind SyntaxKind.SimpleMemberAccessExpression ->
            match names.OfDot m.Name with
            | Some (DataOf _) -> []
            | Some (MethodOf _)
            | Some (Led _)
            | None -> [ Calls (callee dot m) ]
        | :? InvocationExpressionSyntax as call ->
            match names.Parentheses call with
            | TakeElement
            | GiveArguments -> []
            | MayCall -> [ Calls OfInstance ]
        | _ -> []
    /// The places that what e gives may be, or be a part of: any it names, but
    /// in what it only computes with or hands to a call.
    let startsOf (dot: Dot) (e: ExpressionSyntax) : Meaning list =
        let mayGive (n: SyntaxNode) =
            match n with
            | :? ArgumentListSyntax -> not (n.Parent :? InvocationExpressionSyntax)
            | :? BinaryExpressionSyntax
            | :? UnaryExpressionSyntax
            | :? LambdaExpressionSyntax
            | :? SimpleNameSyntax -> false
            | _ -> true
        [ for n in e.DescendantNodesAndSelf mayGive do
              match n, n.Parent with
              | (:? MeExpressionSyntax), (:? MemberAccessExpressionSyntax as m) when (m.Name :? IdentifierNameSyntax) -> Outside (names.OfMe m.Name)
              | (:? InstanceExpressionSyntax), _ -> Outside Instance
              | (:? GlobalNameSyntax as root), _ when not (SyntaxFacts.IsInNamespaceOrTypeContext root) -> Outside (names.OfGlobal root)
              | (:? SimpleNameSyntax as name), _ when not (memberName name || isTyping name) ->
                  match notLocal name with
                  | Some outside -> Outside outside
                  | None -> LocalNamed (lower name.Identifier.ValueText)
              | _ ->
                  match dot with
                  | OfWith target when leadsWithDot n ->
                      Unnamed target.Start
                      yield! target.Names
                  | _ -> ()
                  match n with
                  | :? MemberAccessExpressionSyntax as m ->
                      match names.OfDot m.Name with
                      | Some (DataOf (Some place)) -> Outside place
                      | _ -> ()
                  | _ -> () ]
        |> List.distinct
    let targetOf (dot: Dot) (w: WithBlockSyntax) =
        let places = startsOf dot w.WithStatement.Expression
        let mayBeMethod = places |> List.exists (function Outside (Method _) -> true | _ -> false)
        { Start = w.SpanStart; Names = places; Callee = if mayBeMethod then OfInstance else OfOperand }
    /// What n does, used so, where a dot alone follows on from dot.
    let actsOf (dot: Dot) (used: Use) (n: SyntaxNode) =
        match n with
        | _ when used = Mentioned -> []
        | :? SimpleNameSyntax as name ->
            if memberName name || isTyping name then []
            else
                match notLocal name with
                | Some outside -> naming (Outside outside) outside used
                | None -> [ Names (LocalNamed (lower name.Identifier.ValueText), used) ]
        | :? MemberAccessExpressionSyntax as m ->
            let told = names.OfDot m.Name
            let own =
                match told, used with
                | _, HandedOn -> [ Assumes Assumption.Getter; Defers ]
                | (Some (DataOf _) | Some (Led _)), _ -> [ Assumes Assumption.Getter ]
                | (Some (MethodOf _) | None), (Computed | Changed) when m.IsKind SyntaxKind.SimpleMemberAccessExpression -> [ Calls (callee dot m) ]
                | (Some (MethodOf _) | None), _ -> [ Assumes Assumption.Getter ]
            match told with
            | Some (DataOf (Some place))
            | Some (MethodOf (Some place))
            | Some (Led place) -> Names (Outside place, (if used = HandedOn then Changed else used)) :: own
            | Some (DataOf None)
            | Some (MethodOf None)
            | None -> own
        | :? InstanceExpressionSyntax -> [ Names (Outside Instance, used) ]
        | :? GlobalNameSyntax as root when not (SyntaxFacts.IsInNamespaceOrTypeContext root) -> [ Names (Outside (names.OfGlobal root), used) ]
        // what follows it may be a call, which may change what is before it
        | :? ConditionalAccessExpressionSyntax as c ->
            match c.WhenNotNull with
            | :? MemberAccessExpressionSyntax as m when isNull m.Expression && (match names.OfDot m.Name with Some (DataOf _) -> true | _ -> false) -> [ Assumes Assumption.Getter ]
            | _ -> [ Calls (callee dot n) ]
        | :? InvocationExpressionSyntax as call ->
            match used, names.Parentheses call, call.Expression with
            | Assigned, _, _ -> [ Assumes Assumption.Setter ]
            | _, (TakeElement | GiveArguments), _ -> [ Assumes Assumption.Getter ]
            // o!Key is a value: what calls it calls a delegate
            | _, MayCall, (:? MemberAccessExpressionSyntax as m) when m.IsKind SyntaxKind.SimpleMemberAccessExpression ->
                match names.OfDot m.Name with
                // what a field or property holds is called: a delegate
                | Some (DataOf _) -> [ Calls OfInstance ]
                | Some (MethodOf _)
                | Some (Led _)
                | None -> [ Calls (callee dot m) ]
            | _ -> [ Calls OfInstance ]
        | :? SimpleArgumentSyntax as a when used = Assigned && isByRef a -> lent dot a.Expression
        | :? ThrowStatementSyntax as t when isNull t.Expression -> [ Rethrows ]
        | :? ModifiedIdentifierSyntax as m when not (isNull m.ArrayBounds) -> [ Checks ]
        | :? QueryExpressionSyntax -> [ Runs; Defers ]
        | _ ->
            match kindActs.TryGetValue (n.Kind ()) with
            | true, acts -> acts
            | _ -> [ Unknown ]
    /// The places a With's target may be, named by a dot with nothing before it.
    let dotted dot used (n: SyntaxNode) =
        match dot with
        | OfWith target when leadsWithDot n ->
            let used =
                match used with
                | Computed
                | Called -> Computed
                | Assigned
                | Changed
                | HandedOn -> Changed
                | Mentioned -> Mentioned
            [ for place in Unnamed target.Start :: target.Names -> Names (place, used) ]
        | _ -> []
    let read dot used (n: SyntaxNode) =
        { Acts = actsOf dot used n @ dotted dot used n @ (if handlesErrors && n :? ExecutableStatementSyntax then [ Lands ] else [])
          Boundary =
            match n with
            | :? CatchBlockSyntax -> Catch
            | :? LambdaExpressionSyntax -> Function
            | _ -> Open }
    /// A leaf for a local, or for a name that reads as one, used so.
    let leaf (t: SyntaxToken) flags acts =
        let node = b.Add (offsetSpan t.Span)
        tell b { Acts = acts; Boundary = Open } ignore
        b.Finish (node, Terms.label (Terms.localText (lower t.ValueText)), 0, TermFlags.Local ||| flags)
    // in the statement being built: bare throws with no catch of their own,
    // and members of a With's target, as .Name, with no With of their own
    let mutable rethrows = 0
    let mutable targets = 0
    /// What declaring a local does: a Static one's value outlives the call.
    let declaring (m: ModifiedIdentifierSyntax) =
        let name = lower m.Identifier.ValueText
        let isGivenValue =
            match m.Parent with
            | :? VariableDeclaratorSyntax as d -> not (isNull d.Initializer) || d.AsClause :? AsNewClauseSyntax
            | _ -> false
        if statics.Contains name then [ Names (NoLocal (Member name), (if isGivenValue then Assigned else Computed)) ] else []
    // returns whether the subtree holds a jump, lambdas aside
    let rec build (dot: Dot) (used: Use) (at: SyntaxNode) (n: SyntaxNode) : bool =
        LargeStack.guard ()
        let hole = if valuePosition calls isLocal at then TermFlags.Hole else TermFlags.None
        match n with
        | :? ParenthesizedExpressionSyntax as p -> build dot used at p.Expression
        | :? CallStatementSyntax as c ->
            let node = b.Add (offsetSpan at.Span)
            let before = targets
            tell b (read dot Computed c) (fun () -> build dot Computed c.Invocation c.Invocation |> ignore)
            let root = if targets > before then TermFlags.None else TermFlags.Root
            b.Finish (node, Terms.label (label (string SyntaxKind.ExpressionStatement)), 1, root ||| TermFlags.Wrapper)
            false
        | :? MemberAccessExpressionSyntax as m when (m.Expression :? MeExpressionSyntax) && (m.Name :? IdentifierNameSyntax) ->
            let node = b.Add (offsetSpan at.Span)
            let outside = names.OfMe m.Name
            tell b { Acts = (if used = Mentioned then [] else naming (Outside outside) outside used); Boundary = Open } ignore
            b.Finish (node, Terms.label (Terms.labelOf (label (string SyntaxKind.IdentifierName)) (lower m.Name.Identifier.ValueText)), 0, hole)
            false
        | :? IdentifierNameSyntax as i when isLocal n ->
            if declares i then leaf i.Identifier TermFlags.Binder []
            else
                match notLocal i with
                | Some outside -> naming (NoLocal outside) outside used
                | None -> Names (LocalAt i.Identifier.SpanStart, used) :: alsoType i used
                |> leaf i.Identifier hole
            false
        | :? ModifiedIdentifierSyntax as m when isNull m.ArrayBounds && m.ArrayRankSpecifiers.Count = 0 && not (m.Nullable.IsKind SyntaxKind.QuestionToken) ->
            leaf m.Identifier TermFlags.Binder (declaring m)
            false
        | _ ->
            let node = b.Add (offsetSpan at.Span)
            let throwsBefore, targetsBefore = rethrows, targets
            // the part of a With or ?. the rest reads its target from
            let target: SyntaxNode =
                match n with
                | :? WithBlockSyntax as w -> w.WithStatement
                | :? ConditionalAccessExpressionSyntax as c -> c.Expression
                | _ -> null
            match n with
            | :? MemberAccessExpressionSyntax as m when isNull m.Expression -> targets <- targets + 1
            | :? XmlMemberAccessExpressionSyntax as m when isNull m.Base -> targets <- targets + 1
            | :? ConditionalAccessExpressionSyntax as c when isNull c.Expression -> targets <- targets + 1
            | :? ThrowStatementSyntax as t when isNull t.Expression -> rethrows <- rethrows + 1
            | _ -> ()
            let inBlock = match n with :? WithBlockSyntax as w -> OfWith (targetOf dot w) | _ -> dot
            /// What a dot alone follows on from in a part of n.
            let dotIn (child: SyntaxNode) =
                match n, dot with
                | (:? WithBlockSyntax as w), _ -> if obj.ReferenceEquals (child, w.WithStatement) then dot else inBlock
                | (:? ConditionalAccessExpressionSyntax), OfConditional _ -> dot
                | (:? ConditionalAccessExpressionSyntax as c), _ when obj.ReferenceEquals (child, c.WhenNotNull) -> OfConditional dot
                | (:? ObjectMemberInitializerSyntax), _ -> OfCreated
                | (:? ArgumentListSyntax), OfConditional around -> around
                | _ -> dot
            let mutable targetsLeft = targets
            let words = System.Text.StringBuilder (label (string (n.Kind ())))
            let mutable count = 0
            let mutable jump = isJump n
            let mutable statements: StatementSyntax list = []
            let close () =
                if not statements.IsEmpty then
                    jump <- block (dotIn statements.Head) (List.rev statements) || jump
                    count <- count + 1
                    statements <- []
            tell b (read dot used n) (fun () ->
                for c in n.ChildNodesAndTokens () do
                    if c.IsNode then
                        match c.AsNode () with
                        | :? ExecutableStatementSyntax as s -> statements <- s :: statements
                        | :? EmptyStatementSyntax
                        | :? EndBlockStatementSyntax -> ()
                        | child ->
                            close ()
                            let j = build (dotIn child) (useOf isByRef names.Parentheses used n child) child child
                            count <- count + 1
                            jump <- jump || (j && not (child :? LambdaExpressionSyntax))
                            if obj.ReferenceEquals (child, target) then targetsLeft <- targets
                    else
                        let t = c.AsToken ()
                        match n with
                        | :? ModifiedIdentifierSyntax as m when t.IsKind SyntaxKind.IdentifierToken ->
                            leaf t TermFlags.Binder (declaring m)
                            count <- count + 1
                        | _ -> word t |> Option.iter (fun w -> words.Append(' ').Append w |> ignore)
                close ())
            if logicalNot booleans n then words.Append logicalMark |> ignore
            match n with
            | :? WithBlockSyntax
            | :? ConditionalAccessExpressionSyntax -> targets <- targetsLeft
            | :? ObjectMemberInitializerSyntax -> targets <- targetsBefore
            | :? CatchBlockSyntax -> rethrows <- throwsBefore
            | _ -> ()
            let movable = not jump && rethrows = throwsBefore && targets = targetsBefore
            // what reads a With's target can't be passed to a method holding the With
            let hole = if targets = targetsBefore then hole else TermFlags.None
            let kind =
                match n with
                | :? LocalDeclarationStatementSyntax as d ->
                    if movable && not (isConstant d) then TermFlags.Declares else TermFlags.None
                | :? ExecutableStatementSyntax -> if movable then TermFlags.Root else TermFlags.None
                | _ -> if hole <> TermFlags.None then TermFlags.Root else TermFlags.None
            b.Finish (node, Terms.label (string words), count, hole ||| kind ||| (if isWrapper n then TermFlags.Wrapper else TermFlags.None) ||| (if isScope n then TermFlags.Scope else TermFlags.None))
            match n with
            | :? LocalDeclarationStatementSyntax as d when kind <> TermFlags.None ->
                let left =
                    d.Declarators
                    |> Seq.collect _.Names
                    |> Seq.map (fun m -> Terms.label (Terms.localText (lower m.Identifier.ValueText)))
                    |> Set.ofSeq
                for struct (i, local, _, binder) in b.Locals node do
                    if binder && left.Contains local then b.Mark (i, TermFlags.Outlives)
            | _ -> ()
            jump
    and block dot (statements: StatementSyntax seq) =
        let node = b.Add ValueNone
        let mutable count = 0
        let mutable jump = false
        let mutable first, past = 0, 0
        for s in statements do
            if not (s :? EmptyStatementSyntax) then
                if count = 0 then first <- s.SpanStart
                past <- s.Span.End
                jump <- build dot Computed s s || jump
                count <- count + 1
        if count > 0 then b.Span (node, { OffsetSpan.Offset = first; OffsetSpan.Length = past - first })
        b.Finish (node, Terms.label (label (string Terms.MadeUp.Block)), count, TermFlags.Sequence ||| TermFlags.Scope)
        jump
    let top = b.Add ValueNone
    let bodies = bodies n
    for statements in bodies do block OfNothing statements |> ignore
    b.Finish (top, Terms.label Terms.bodyText, bodies.Length, TermFlags.None)
    Canonical.apply rewrites b.Term

/// VB names ignore case: body tokens spell names and keywords in lower case.
let private lowerNames (t: Token) =
    match t.Kind with
    | Identifier
    | Keyword -> { t with Text = lower t.Text }
    | _ -> t

/// What is known of the names a definition uses. The compiler is asked alone
/// where it read the definition, not where its project compiles another branch of an #If.
let private namesOf model nodes (resolved: Resolved) =
    let ofFile = fileNames model nodes
    match resolved.Names with
    | None -> fun _ -> ofFile
    | Some facts ->
        let ofTypes = checkedNames facts
        let lines = [| for KeyValue (struct (line, _), _) in facts -> line |]
        fun (definition: SyntaxNode) ->
            let first = System.Array.BinarySearch (lines, startLine definition)
            let first = if first < 0 then ~~~first else first
            if first < lines.Length && lines[first] <= endLine definition then ofTypes else ofFile

let private unitOf fieldsOf namesOf model statics modules (values: HashSet<string>) (marks: Set<string>) (calls: Calls) (n: SyntaxNode) : ParsedUnit =
    let ts = tokensOf n
    let name, kind = nameAndKind n
    let attrs = attributes n
    let testAttributes = if kind = DefinitionKind.Method then List.filter (isTestAttribute marks SourceLanguage.VisualBasic) attrs else []
    let kind = if testAttributes.IsEmpty then kind else DefinitionKind.Test
    let parameters = paramCount n
    let code =
        match n with
        | :? MethodBlockBaseSyntax as m ->
            let ps = if isNull m.BlockStatement.ParameterList then [] else tokensOf m.BlockStatement.ParameterList
            ps @ (m.Statements |> Seq.collect tokensOf |> List.ofSeq)
        | :? PropertyBlockSyntax as p -> p.Accessors |> Seq.collect (fun a -> a.Statements |> Seq.collect tokensOf) |> List.ofSeq
        | _ -> ts
    let ls = locals n
    let lowered = Set.map lower ls
    let isHidden: string -> SyntaxNode -> bool = hiddenIn model name n
    let isLocal (id: SimpleNameSyntax) =
        let name = lower id.Identifier.ValueText
        lowered.Contains name && not (id :? GenericNameSyntax) && isHidden name (id :> SyntaxNode)
    let owner, fields = fieldsOf n
    let uses, fieldRoles = nameUses (says statics modules values isLocal) n, fieldRolesOf isHidden lowered fields n |> markComparisons n
    let tokensOfKind kinds = textsOfKind kinds ts
    { Name = name
      Kind = kind
      Container = containerOf n
      FieldOwner = owner
      FieldsDeclaredIn = Map.empty
      Span = sourceSpan n
      Helpers = []
      Params = parameters
      Private = isPrivate n
      Pinned = pinned n name
      Fixture = isFixture SourceLanguage.VisualBasic kind name attrs
      Operators = tokensOfKind [ Keyword; Operator ]
      Operands = tokensOfKind [ Identifier; Literal; StringLiteral ]
      Decisions = decisions noHelpers n
      Flow = flow noHelpers n
      Lloc = lloc n
      Tokens = normalize ls code
      BodyTokens = bodyTokens structure lowered (labels namesOther n) uses fieldRoles (bodyCode n |> Seq.map lowerNames)
      Forwards = forwards isLocal values n
      Spellings = spellingsOf uses fieldRoles (bodyCode n)
      Term = Some (termOf (namesOf n) isHidden calls ls n)
      References =
        let declared = declaredToken n |> Option.map (fun t -> t.SyntaxTree.GetLineSpan(t.Span).StartLinePosition)
        let own (t: Token) = declared |> Option.exists (fun p -> p.Line + 1 = t.Line && p.Character + 1 = t.Column)
        references ls (ts |> List.filter (own >> not))
      TestFacts = if kind = DefinitionKind.Test then Some (RoslynTests.facts tests marks n testAttributes name (TestKind.FromParameters parameters)) else None }

// --- lint -----------------------------------------------------------------

let private isBoolLiteral (e: ExpressionSyntax) =
    e.IsKind SyntaxKind.TrueLiteralExpression || e.IsKind SyntaxKind.FalseLiteralExpression

let private isZero (e: ExpressionSyntax) = e.IsKind SyntaxKind.NumericLiteralExpression && e.ToString () = "0"

let private isCountCall (e: ExpressionSyntax) =
    match e with
    | :? InvocationExpressionSyntax as i ->
        (isNull i.ArgumentList || i.ArgumentList.Arguments.Count = 0)
        && (match i.Expression with
            | :? MemberAccessExpressionSyntax as m -> sameName SourceLanguage.VisualBasic m.Name.Identifier.ValueText "Count"
            | _ -> false)
    | _ -> false

let private inLoopBody (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.takeWhile (fun a -> not (a :? LambdaExpressionSyntax || isUnitNode a))
    |> Seq.exists loop

/// Is e a string literal, a & concatenation, or a + that adds a string?
/// Without types, conservatively nothing else is taken for a string.
let rec private isStringValue (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> isStringValue p.Expression
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AddExpression -> isStringValue b.Left || isStringValue b.Right
    | _ -> e.IsKind SyntaxKind.ConcatenateExpression || e.IsKind SyntaxKind.StringLiteralExpression || e :? InterpolatedStringExpressionSyntax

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

/// The catch block n is in, unless a lambda comes between.
let private enclosingCatch (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.takeWhile (fun a -> not (a :? LambdaExpressionSyntax || isUnitNode a))
    |> Seq.tryPick (function :? CatchBlockSyntax as c -> Some c | _ -> None)

/// Does e hand on the variable name whole: as itself, cast or parenthesised, as
/// an argument of a call or creation, an element of a collection, a branch of an
/// If() or an initializer's value? Its members (name.Message) don't count.
let rec private passesWhole name (e: ExpressionSyntax) =
    let any (es: ExpressionSyntax seq) = es |> Seq.exists (passesWhole name)
    let args (a: ArgumentListSyntax) =
        not (isNull a) && any (a.Arguments |> Seq.choose (function :? SimpleArgumentSyntax as s -> Some s.Expression | _ -> None))
    let elements (c: CollectionInitializerSyntax) = not (isNull c) && any c.Initializers
    match e with
    | :? IdentifierNameSyntax as i -> sameName SourceLanguage.VisualBasic i.Identifier.ValueText name
    | :? ParenthesizedExpressionSyntax as p -> passesWhole name p.Expression
    | :? CastExpressionSyntax as c -> passesWhole name c.Expression
    | :? PredefinedCastExpressionSyntax as c -> passesWhole name c.Expression
    | :? TernaryConditionalExpressionSyntax as t -> any [ t.WhenTrue; t.WhenFalse ]
    | :? BinaryConditionalExpressionSyntax as b -> any [ b.FirstExpression; b.SecondExpression ]
    | :? InvocationExpressionSyntax as i -> args i.ArgumentList
    | :? ObjectCreationExpressionSyntax as o ->
        args o.ArgumentList
        || match o.Initializer with
           | :? ObjectMemberInitializerSyntax as m ->
               m.Initializers
               |> Seq.exists (function
                   | :? NamedFieldInitializerSyntax as f -> passesWhole name f.Expression
                   | :? InferredFieldInitializerSyntax as f -> passesWhole name f.Expression
                   | _ -> false)
           | :? ObjectCollectionInitializerSyntax as c -> elements c.Initializer
           | _ -> false
    | :? ArrayCreationExpressionSyntax as a -> elements a.Initializer
    | :? CollectionInitializerSyntax as c -> elements c
    | _ -> false

/// Does the Throw at n make a new exception in a Catch without handing it the
/// caught one whole? A Catch that names none can't hand it on either.
let private dropsCaught (n: SyntaxNode) (thrown: ExpressionSyntax) =
    match thrown, enclosingCatch n with
    | (:? ObjectCreationExpressionSyntax as e), Some c ->
        match Option.ofObj c.CatchStatement.IdentifierName with
        | None -> true
        | Some caught -> not (passesWhole caught.Identifier.ValueText e)
    | _ -> false

/// The condition n tests: If, ElseIf, While, Do or Loop, a ternary If or a Catch filter.
let private conditionOf (n: SyntaxNode) : SyntaxNode option =
    match n with
    | :? IfStatementSyntax as s -> Some s.Condition
    | :? ElseIfStatementSyntax as s -> Some s.Condition
    | :? SingleLineIfStatementSyntax as s -> Some s.Condition
    | :? WhileStatementSyntax as s -> Some s.Condition
    | :? WhileOrUntilClauseSyntax as c -> Some c.Condition
    | :? TernaryConditionalExpressionSyntax as e -> Some e.Condition
    | :? CatchFilterClauseSyntax as f -> Some f.Filter
    | _ -> None

let private logicalKinds =
    set [ SyntaxKind.AndAlsoExpression; SyntaxKind.OrElseExpression; SyntaxKind.AndExpression; SyntaxKind.OrExpression ]

/// The AndAlso, OrElse, And and Or in a condition, those in its lambdas left out.
let private logicalCount (c: SyntaxNode) =
    c.DescendantNodesAndSelf (fun d -> not (d :? LambdaExpressionSyntax))
    |> Seq.filter (fun d -> logicalKinds.Contains (d.Kind ()))
    |> Seq.length

let private codeLine =
    System.Text.RegularExpressions.Regex (
        @"^(?:(?:Dim|ReDim|Set|Call|Return|Throw|If|ElseIf|While|Do|For|Using|With|Select|Case|Try|Catch)\b(?=.*(?:\w[(.]|[=<>]|\bThen$)).*"
        + @"|End (?:If|Sub|Function|Property|Using|With|Select|Try|While|Class)|Next(?: \w+)?|Else|Loop|Exit (?:Sub|Function|Property|For|Do|While)"
        + @"|[A-Za-z_][\w.]*\(.*\)|[A-Za-z_][\w.]*(?:\(.*\))?\s*[-+&]?=\s*[^=\s].*)$"
    )

/// VB keywords are capitalized, so no plain lower-case word is one.
let private looksLikeCode = Lint.looksLikeCode codeLine Set.empty

/// The ' and REM comments alone on their lines (line, column, text after the delimiter).
let private lineComments (root: SyntaxNode) =
    let source = root.SyntaxTree.GetText ()
    let body (text: string) =
        if text.StartsWith ("REM", System.StringComparison.OrdinalIgnoreCase) then text.Substring 3 else text.TrimStart ([| '\''; '‘'; '’' |])
    root.DescendantTrivia ()
    |> Seq.filter (fun t -> t.IsKind SyntaxKind.CommentTrivia && not (t.ToString().StartsWith "'''"))
    |> Seq.choose (fun t ->
        let p = root.SyntaxTree.GetLineSpan(t.Span).StartLinePosition
        let before = source.Lines[p.Line].ToString().Substring (0, p.Character)
        if System.String.IsNullOrWhiteSpace before then Some (p.Line + 1, p.Character + 1, body (t.ToString ())) else None)

let private lints path (root: SyntaxNode) =
    let at = findingAt path
    [ for n in root.DescendantNodes () do
          match conditionOf n |> Option.filter (isNull >> not) |> Option.map (fun c -> c, logicalCount c) with
          | Some (c, count) when count >= Lint.conditionLimit -> yield Lint.complexCondition path (sourceSpan c).Start count
          | _ -> ()
          match n with
          | :? CatchBlockSyntax as c when c.Statements.Count = 0 ->
              let commented = c.DescendantTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.CommentTrivia)
              if not commented then yield at LintRule.EmptyCatch n
          | :? ThrowStatementSyntax as t when (t.Expression :? IdentifierNameSyntax) ->
              let name = (t.Expression :?> IdentifierNameSyntax).Identifier.ValueText
              let caught =
                  n.Ancestors ()
                  |> Seq.tryPick (function :? CatchBlockSyntax as c -> Some c | _ -> None)
                  |> Option.bind (fun c -> Option.ofObj c.CatchStatement.IdentifierName)
                  |> Option.map _.Identifier.ValueText
              if caught |> Option.exists (fun c -> System.String.Equals (c, name, System.StringComparison.OrdinalIgnoreCase)) then
                  yield at LintRule.RethrowCaught n
          | :? ThrowStatementSyntax as t when dropsCaught n t.Expression -> yield at LintRule.ThrowWithoutInner n
          | :? MethodBlockSyntax as m ->
              let s = m.SubOrFunctionStatement
              let isAsync = s.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.AsyncKeyword)
              let ps = if isNull s.ParameterList then 0 else s.ParameterList.Parameters.Count
              let handler = not (isNull s.HandlesClause) || ps = 2
              if m.IsKind SyntaxKind.SubBlock && isAsync && not handler then yield at LintRule.AsyncVoid n
              let isPublic = s.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.PublicKeyword)
              let documented = s.GetLeadingTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.DocumentationCommentTrivia)
              if isPublic && not documented then yield at LintRule.MissingDocstring n
          | :? InvocationExpressionSyntax as i when not (isNull i.Expression) ->
              let callee = i.Expression.ToString ()
              if sameName SourceLanguage.VisualBasic callee "GC.Collect" || sameName SourceLanguage.VisualBasic callee "System.GC.Collect" then yield at LintRule.GcCollect n
              match i.Expression with
              | :? MemberAccessExpressionSyntax as m when isNull i.ArgumentList || i.ArgumentList.Arguments.Count = 0 ->
                  let name = m.Name.Identifier.ValueText
                  let blocking =
                      sameName SourceLanguage.VisualBasic name "Wait"
                      || sameName SourceLanguage.VisualBasic name "GetResult"
                         && not (isNull m.Expression)
                         && m.Expression.ToString().EndsWith ("GetAwaiter()", System.StringComparison.OrdinalIgnoreCase)
                  if blocking then yield at LintRule.BlockingWait n
              | _ -> ()
          | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.EqualsExpression || b.IsKind SyntaxKind.NotEqualsExpression ->
              if isBoolLiteral b.Left || isBoolLiteral b.Right then yield at LintRule.BoolLiteralComparison n
              if comparesCountWithNone b then yield at LintRule.CountForAny n
          | :? BinaryExpressionSyntax as b when comparesCountWithNone b -> yield at LintRule.CountForAny n
          | :? AssignmentStatementSyntax as a when (a.IsKind SyntaxKind.ConcatenateAssignmentStatement || a.IsKind SyntaxKind.AddAssignmentStatement && isStringValue a.Right) && inLoopBody n ->
              yield at LintRule.StringConcatInLoop n
          | _ -> () ]
    @ Lint.commentedOutCode path looksLikeCode (lineComments root)

// --- the file -------------------------------------------------------------

let private commentKinds =
    set [ SyntaxKind.CommentTrivia; SyntaxKind.DocumentationCommentTrivia; SyntaxKind.DisabledTextTrivia ]

/// The file at path; marks are the attributes that make a method a test, and
/// resolved what its project's type check settled.
let parse (marks: Set<string>) (resolved: Resolved) (path: string) (source: string) : ParsedFile =
    let tree = VisualBasicSyntaxTree.ParseText (source, parseOptions, path)
    let root = tree.GetRoot ()
    let model = lazy (VisualBasicCompilation.Create("File", [ tree ]).GetSemanticModel (tree, false))
    let trivia = root.DescendantTrivia (fun _ -> true) |> Seq.filter (fun t -> commentKinds.Contains (t.Kind ())) |> List.ofSeq
    let codeLines =
        root.DescendantTokens ()
        |> Seq.filter (fun t -> not (ignoredTokens.Contains (t.Kind ())) && t.Span.Length > 0)
        |> Seq.collect (fun t -> spanLines tree t.Span)
    let commentLines = trivia |> Seq.collect (fun t -> spanLines tree t.Span)
    let classes = lineClasses (lineCount source) codeLines commentLines
    let extents =
        root.DescendantNodes ()
        |> Seq.filter (fun n -> isUnitNode n || n :? TypeBlockSyntax || n :? ExecutableStatementSyntax)
        |> Seq.map (fun n -> (sourceSpan n).Lines)
        |> List.ofSeq
    let comments =
        trivia
        |> Seq.filter (fun t -> t.IsKind SyntaxKind.CommentTrivia)
        |> Seq.map (fun t ->
            let p = tree.GetLineSpan t.Span
            p.StartLinePosition.Line + 1, p.StartLinePosition.Character + 1, t.ToString ())
    let nodes = root.DescendantNodes () |> List.ofSeq
    let fileTokens = tokensOf root
    { Namespaces = nodes |> List.choose (function :? NamespaceBlockSyntax as ns -> Some (ns.NamespaceStatement.Name.ToString ()) | _ -> None) |> List.distinct
      Imports = nodes |> List.choose (function :? SimpleImportsClauseSyntax as i -> Some (i.Name.ToString ()) | _ -> None) |> List.distinct
      Declares =
        nodes
        |> List.choose (function
            | :? TypeBlockSyntax as t -> Some t.BlockStatement.Identifier.ValueText
            | :? EnumBlockSyntax as e -> Some e.EnumStatement.Identifier.ValueText
            | :? DelegateStatementSyntax as d -> Some d.Identifier.ValueText
            | _ -> None)
        |> List.distinct
      Mentions = mentions fileTokens
      TopDecisions = decisions isUnitNode root
      TopFlow = flow isUnitNode root
      Units = nodes |> List.filter isUnitNode |> List.map (unitOf (fieldsByType (fun _ -> true) ownerOf fields nodes) (namesOf model nodes resolved) model (staticsOf nodes) (modulesOf nodes) (valuesOf nodes) marks { Declared = byRefs nodes; Resolved = resolved })
      Values = []
      Tokens = normalize (locals root) fileTokens
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Lints = lints path root }

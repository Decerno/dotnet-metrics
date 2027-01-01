/// C# and VB projects compiled with Roslyn, for what their adapters guess from
/// syntax.
module DotnetMetrics.RoslynCheck

open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Linq
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.Operations
open Microsoft.CodeAnalysis.VisualBasic
open Microsoft.CodeAnalysis.VisualBasic.Syntax
open DotnetMetrics.Projects

/// What a method or an initializer does.
type private Body = { Root: SyntaxNode; Operations: IOperation array }

/// The operations of a VB file's methods, and of its fields' and properties'
/// initializers, each once: asking the model for one at a time walks the
/// expression around it again each time. Calls in array bounds, enumeration
/// members and parameters' defaults outside them are left to syntax.
let private bodiesIn (model: SemanticModel) : Body list =
    let given (initializer: EqualsValueSyntax) (clause: AsClauseSyntax) : SyntaxNode list =
        [ if not (isNull initializer) then initializer
          match clause with
          | :? AsNewClauseSyntax as c -> c.NewExpression
          | _ -> () ]
    let roots (n: SyntaxNode) : SyntaxNode list =
        match n with
        | :? MethodBlockBaseSyntax -> [ n ]
        | :? VariableDeclaratorSyntax as v when (v.Parent :? FieldDeclarationSyntax) -> given v.Initializer v.AsClause
        | :? PropertyStatementSyntax as p -> given p.Initializer p.AsClause
        | _ -> []
    let isInside (n: SyntaxNode) = n :? MethodBlockBaseSyntax
    [ for n in model.SyntaxTree.GetRoot().DescendantNodes (fun n -> not (isInside n)) do
          for root in roots n do
              match model.GetOperation root with
              | null -> { Root = root; Operations = [||] }
              | operation -> { Root = root; Operations = Array.ofSeq (operation.DescendantsAndSelf ()) } ]

/// Whether each argument of a call or construction the model resolves is
/// passed ByRef. Arrays and properties take nothing ByRef, and an argument in
/// parentheses of its own is passed a copy; a late-bound or unresolved call is
/// left to syntax.
let private byRefIn (bodies: Body list) =
    let settled = Dictionary<int * int, bool> ()
    for operation in bodies |> Seq.collect _.Operations do
        let list =
            match operation.Syntax with
            | :? InvocationExpressionSyntax as i -> i.ArgumentList
            | :? ObjectCreationExpressionSyntax as o -> o.ArgumentList
            | _ -> null
        if not (isNull list) then
            let passed =
                match operation with
                | :? IInvocationOperation as i -> Some (List.ofSeq i.Arguments)
                | :? IObjectCreationOperation as o -> Some (List.ofSeq o.Arguments)
                | :? IArrayElementReferenceOperation
                | :? IPropertyReferenceOperation -> Some []
                | _ -> None
            match passed with
            | Some passed ->
                let byRef = HashSet<SyntaxNode> (passed |> Seq.filter (fun p -> not (isNull p.Parameter) && p.Parameter.RefKind <> RefKind.None) |> Seq.map _.Syntax, HashIdentity.Reference)
                for a in list.Arguments do
                    settled[(Roslyn.startLine a, Roslyn.startColumn a)] <- byRef.Contains a && not (VisualBasic.passedACopy a)
            | None -> ()
    fun at ->
        match settled.TryGetValue at with
        | true, b -> Some b
        | _ -> None

/// The name an expression ends with, as Total in o.Total, and in o.Total(1).
let rec private lastName (n: SyntaxNode) : SimpleNameSyntax option =
    match n with
    | :? UnaryExpressionSyntax as u when u.IsKind SyntaxKind.AddressOfExpression -> lastName u.Operand
    | :? SimpleNameSyntax as name -> Some name
    | :? MemberAccessExpressionSyntax as m -> Some m.Name
    | :? InvocationExpressionSyntax as i when not (isNull i.Expression) ->
        match i.Expression with
        | :? InvocationExpressionSyntax -> None
        | e -> lastName e
    | _ -> None

/// What the model says each name in a VB file's methods stands for, and which
/// parentheses after one take an element or give a property its arguments.
let private namesIn (model: SemanticModel) (bodies: Body list) : NameFacts =
    let facts = Dictionary<struct (int * int), Meant> ()
    let place (at: Text.TextSpan) =
        let p = model.SyntaxTree.GetLineSpan(at).StartLinePosition
        struct (p.Line + 1, p.Character + 1)
    let declaredBy: TypeBlockSyntax -> INamedTypeSymbol =
        FSharpPlus.Memoization.memoizeN (fun block -> ModelExtensions.GetDeclaredSymbol (model, block.BlockStatement) :?> INamedTypeSymbol)
    /// A type as the code of another sees it.
    let scopeOf: INamedTypeSymbol -> INamedTypeSymbol -> Scope =
        FSharpPlus.Memoization.memoizeN (fun around t -> if Roslyn.isOwn t around then OwnScope else OtherScope (t.OriginalDefinition.ToDisplayString ()))
    let holder around (s: ISymbol) =
        match s with
        // an extension method runs in its module, whatever it is called on
        | :? IMethodSymbol as m when not (isNull m.ReducedFrom) -> ItsType (scopeOf around m.ReducedFrom.ContainingType)
        | _ -> if s.IsStatic then ItsType (scopeOf around s.ContainingType) else AnObject
    let value around (s: ISymbol) =
        let kept = match s with :? IFieldSymbol as f when not (isNull f.AssociatedSymbol) -> f.AssociatedSymbol | _ -> s
        match kept with
        | :? IPropertySymbol as p when p.IsWithEvents -> HandledValue
        | _ -> Value (kept.Name.ToLowerInvariant (), holder around kept)
    let isLoopVariable (n: SyntaxNode) =
        match n.Parent with
        | :? ForStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, n)
        | :? ForEachStatementSyntax as f -> obj.ReferenceEquals (f.ControlVariable, n)
        | _ -> false
    /// A loop's own variable is declared where it is named.
    let variable (n: SyntaxNode) (s: ISymbol) =
        if isLoopVariable n && s.Locations |> Seq.exists (fun l -> l.SourceSpan = n.Span) then LoopVariable else Variable
    let meantBy around (name: SimpleNameSyntax) (s: ISymbol) =
        match s with
        | :? IMethodSymbol as m -> Some (Callable (holder around m))
        | :? IFieldSymbol
        | :? IPropertySymbol
        | :? IEventSymbol -> Some (value around s)
        | :? INamedTypeSymbol as t -> Some (Container (scopeOf around t))
        | :? INamespaceSymbol as n -> Some (Container (OtherScope (n.ToDisplayString ())))
        | :? ILocalSymbol -> Some (variable name s)
        | :? IParameterSymbol
        | :? IRangeVariableSymbol -> Some Variable
        | _ -> None
    /// The symbol an operation refers to by a name in the code.
    let referred (operation: IOperation) : ISymbol option =
        match operation with
        // what a query declares is a member of a type the compiler makes, but a variable in the code
        | :? IPropertyReferenceOperation as r when r.Property.ContainingType.IsAnonymousType -> None
        | :? IMemberReferenceOperation as r -> Some r.Member
        // what is before the parentheses of a delegate's call is a value of its own
        | :? IInvocationOperation as r when r.TargetMethod.MethodKind <> MethodKind.DelegateInvoke -> Some r.TargetMethod
        | :? ILocalReferenceOperation as r -> Some r.Local
        | :? IParameterReferenceOperation as r -> Some r.Parameter
        | _ -> None
    let parenthesesOf (operation: IOperation) =
        match operation with
        | :? IArrayElementReferenceOperation -> Some Element
        | :? IPropertyReferenceOperation as r ->
            match operation.Syntax with
            | :? InvocationExpressionSyntax as i when not (isNull r.Instance) && not r.Instance.IsImplicit && obj.ReferenceEquals (r.Instance.Syntax, i.Expression) -> Some Element
            | _ -> Some PropertyArguments
        | _ -> None
    /// The compiler makes operations of its own, such as a list's Add for each
    /// value it starts with, and gives them the code of others: those tell nothing of it.
    let readOperation around (operation: IOperation) =
        if not operation.IsImplicit then
            match lastName operation.Syntax, referred operation with
            | Some name, Some symbol when symbol.Name.Equals (name.Identifier.ValueText, System.StringComparison.OrdinalIgnoreCase) ->
                meantBy around name symbol |> Option.iter (fun meant -> facts.TryAdd (place name.Identifier.Span, meant) |> ignore)
            | _ -> ()
            match operation.Syntax, parenthesesOf operation with
            | (:? InvocationExpressionSyntax as i), Some meant when not (isNull i.ArgumentList) -> facts[place i.ArgumentList.OpenParenToken.Span] <- meant
            | _ -> ()
    // no operation stands for a type or namespace, nor for a range variable in some clauses
    let readTypes around (method: SyntaxNode) =
        // a type's name stands for it all through a method
        let types = Dictionary<string, Meant> System.StringComparer.OrdinalIgnoreCase
        let ask (key: string) (name: SimpleNameSyntax) =
            match types.TryGetValue key with
            | true, meant -> Some meant
            | _ ->
                let info = model.GetSymbolInfo name
                let symbol = if isNull info.Symbol && info.CandidateReason <> CandidateReason.LateBound then Seq.tryHead info.CandidateSymbols |> Option.toObj else info.Symbol
                let meant = meantBy around name symbol
                match meant with
                | Some (Container _ as t) -> types[key] <- t
                | _ -> ()
                meant
        /// Tells what name stands for, and the names that go on from it while
        /// they lead through types and namespaces. path is the whole up to name.
        let rec follow (path: ExpressionSyntax) (name: SimpleNameSyntax) =
            let here = place name.Identifier.Span
            if not (facts.ContainsKey here) then
                match ask (path.ToString ()) name with
                | None -> ()
                | Some meant ->
                    facts[here] <- meant
                    match meant, path.Parent with
                    | Container _, (:? MemberAccessExpressionSyntax as longer) when obj.ReferenceEquals (longer.Expression, path) -> follow longer longer.Name
                    | _ -> ()
        for n in method.DescendantNodes () do
            match n, n.Parent with
            | _, (:? MemberAccessExpressionSyntax as path) when obj.ReferenceEquals (path.Name, n) -> if path.Expression :? GlobalNameSyntax then follow path path.Name
            | (:? SimpleNameSyntax as name), _ when not (SyntaxFacts.IsInNamespaceOrTypeContext name) -> follow name name
            | _ -> ()
    for body in bodies do
        match body.Root with
        | :? MethodBlockBaseSyntax as method ->
            match method.Ancestors () |> Seq.tryPick tryUnbox<TypeBlockSyntax> with
            | Some block ->
                let around = declaredBy block
                for operation in body.Operations do readOperation around operation
                readTypes around method
            | None -> ()
        | _ -> ()
    facts |> Seq.map (fun f -> f.Key, f.Value) |> Map.ofSeq

type private Language =
    { Name: string
      Parse: string list -> string -> CommandLineArguments
      ParseTree: string -> ParseOptions -> string -> SyntaxTree
      Create: string -> SyntaxTree list -> MetadataReference list -> CompilationOptions -> Compilation
      Facts: SemanticModel -> SyntaxTree -> FileFacts }

let private csharp =
    { Name = LanguageNames.CSharp
      Parse = fun arguments dir -> CSharpCommandLineParser.Default.Parse (arguments, dir, null)
      ParseTree = fun text options path -> CSharpSyntaxTree.ParseText (text, options :?> CSharpParseOptions, path)
      Create = fun name trees references options -> CSharpCompilation.Create (name, trees, references, options :?> CSharpCompilationOptions)
      Facts =
        fun model tree ->
            { Path = tree.FilePath
              Places =
                CSharp.dataGuesses model (tree.GetRoot ())
                |> List.choose (fun (name, at, guess) ->
                    CSharp.readsData model name
                    |> Option.map (fun declaredIn ->
                        let answer =
                            match declaredIn with
                            | Some owner -> Resolution.DataRead (owner, Set.empty)
                            | None -> Resolution.NotData
                        at, { Answer = answer; Guess = guess }))
                |> Map.ofList
              Names = None } }

/// MSBuild takes the backslashes of a VB project's /define: for a path's and
/// turns them on Linux and macOS, as in _MyType=/"Empty/".
let private quoted (argument: string) =
    if argument.StartsWith ("/define:", System.StringComparison.OrdinalIgnoreCase) then argument.Replace ("/\"", "\\\"") else argument

let private visualBasic =
    { Name = LanguageNames.VisualBasic
      Parse = fun arguments dir -> VisualBasicCommandLineParser.Default.Parse (List.map quoted arguments, dir, null)
      ParseTree = fun text options path -> VisualBasicSyntaxTree.ParseText (text, options :?> VisualBasicParseOptions, path)
      Create = fun name trees references options -> VisualBasicCompilation.Create (name, trees, references, options :?> VisualBasicCompilationOptions)
      Facts =
        fun model tree ->
            let bodies = bodiesIn model
            { Path = tree.FilePath
              Places = VisualBasic.byRefGuesses (tree.GetRoot ()) |> settledPlaces Resolution.ByRef (byRefIn bodies)
              Names = Some (namesIn model bodies) } }

let private compilerOf (p: Evaluated) =
    match p.Language with
    | SourceLanguage.CSharp -> csharp
    | SourceLanguage.VisualBasic -> visualBasic
    | SourceLanguage.FSharp -> invalidOp $"{Path.GetFileName p.File} is an F# project, which Roslyn doesn't compile"

/// What a compilation declares, as the assembly another language's compiler
/// reads; None when its declarations have errors. Its public key goes when the
/// key to sign with isn't there.
let private metadataOf (compilation: Compilation) =
    let emit (c: Compilation) =
        use image = new MemoryStream ()
        if (c.Emit (image, options = Emit.EmitOptions (metadataOnly = true))).Success then Some (image.ToArray ()) else None
    let unsigned () = compilation.WithOptions (compilation.Options.WithCryptoKeyFile(null).WithCryptoKeyContainer(null).WithDelaySign (System.Nullable ()))
    emit compilation |> Option.orElseWith (unsigned >> emit)

/// The projects' compilations, made as they are asked for. find tells the
/// project a reference is to.
type Compilations (find: Reference -> Evaluated option) =
    let made = Dictionary<struct (string * string option), Compilation * SyntaxTree list> ()
    let images = Dictionary<struct (string * string option), byte array option> ()
    // shared by the projects that read them, which else each hold a copy
    let file: string -> PortableExecutableReference = FSharpPlus.Memoization.memoizeN (fun path -> MetadataReference.CreateFromFile path)
    let generators = SourceGenerators.Runner ()
    let generatorFailures = ResizeArray<ProjectFailure> ()

    /// A project's compilation, named as its compiler's /out: names the
    /// assembly, and the trees of its own files. A project it references that
    /// is loaded too is read as it now is, so it need not be built, but for an
    /// F# one; any other reference is read from its file, if there is one.
    member this.Of (p: Evaluated) : Compilation * SyntaxTree list =
        let key = p.Key
        match made.TryGetValue key with
        | true, c -> c
        | _ ->
            let language = compilerOf p
            let dir = Path.GetDirectoryName p.File
            let parsed = language.Parse p.Arguments dir
            for e in parsed.Errors do
                if e.Severity = DiagnosticSeverity.Error then raise (CannotLoad (TypeCheck, $"{Path.GetFileName p.File}: {e.GetMessage ()}"))
            let fromProjects =
                p.References |> List.choose (fun r -> find r |> Option.filter (isFSharp >> not) |> Option.map (fun q -> Path.GetFullPath r.Path, q)) |> Map.ofList
            let references =
                [ for r in parsed.MetadataReferences do
                      let path = Path.GetFullPath (r.Reference, dir)
                      match fromProjects.TryFind path with
                      | Some q when (compilerOf q).Name = language.Name -> (fst (this.Of q)).ToMetadataReference (r.Properties.Aliases, r.Properties.EmbedInteropTypes) :> MetadataReference
                      | Some q -> MetadataReference.CreateFromImage (ImmutableArray.Create<byte> (this.Declared q), r.Properties)
                      | None when File.Exists path -> (file path).WithProperties r.Properties
                      | None -> () ]
            let trees =
                parsed.SourceFiles
                |> Seq.map (fun f -> Path.GetFullPath f.Path)
                |> Seq.filter File.Exists
                |> Seq.map (fun path -> language.ParseTree (File.ReadAllText path) parsed.ParseOptions path)
                |> List.ofSeq
            let name = parsed.CompilationName |> Option.ofObj |> Option.defaultWith (fun () -> Path.GetFileNameWithoutExtension p.File)
            let options = parsed.CompilationOptions.WithStrongNameProvider (DesktopStrongNameProvider parsed.KeyFileSearchPaths)
            let compilation, failures = language.Create name trees references options |> generators.Run parsed
            generatorFailures.AddRange (failures |> List.map (fun why -> { Project = p.File; Stage = SourceGeneration; Reason = why }))
            let c = compilation, trees
            made[key] <- c
            c

    /// Why source generators failed in the projects compiled so far.
    member _.GeneratorFailures = generatorFailures |> Seq.distinct |> List.ofSeq

    /// What a project declares, for a compiler of another language.
    member this.Declared (p: Evaluated) : byte array =
        let key = p.Key
        let image =
            match images.TryGetValue key with
            | true, image -> image
            | _ ->
                let image = metadataOf (fst (this.Of p))
                images[key] <- image
                image
        image |> Option.defaultWith (fun () -> raise (CannotLoad (ReferenceResolution, $"{Path.GetFileName p.File} has errors in its declarations")))

/// What compiling the C# and VB projects among projects settles.
let check (compilations: Compilations) (projects: Evaluated list) : Checked =
    projects
    |> List.filter (isFSharp >> not)
    |> Checked.each (fun p ->
        let compilation, trees = compilations.Of p
        [ for tree in trees do
              let model = compilation.GetSemanticModel tree
              let errors = model.GetDiagnostics () |> Seq.exists (fun d -> d.Severity = DiagnosticSeverity.Error && not d.IsWarningAsError)
              if errors then Checked.ofTypeErrors tree.FilePath else Checked.ofFile ((compilerOf p).Facts model tree) ])

/// The F# adapter: the untyped syntax tree of FSharp.Compiler.Service and its
/// tokenizer read into the model the metrics share.
///
/// The decision table (cyclomatic complexity):
///   if and elif -> 1 each
///   match, match!, function -> 1 per clause after the first, 1 per when guard
///   try/with -> 1 per handler, 1 per when guard
///   while, while!, for -> 1 each
///   && and || -> 1 each
///
/// Cognitive complexity: if adds 1 plus nesting depth, elif a flat 1; match,
/// try/with handlers and loops add 1 plus nesting depth; a run of like logical
/// operators adds a flat 1; lambdas and object expressions add nothing but nest
/// what they hold. A function defined inside another (a local let with
/// arguments) is a named helper, measured as a unit of its own.
module DotnetMetrics.FSharpLang

open System
open System.Collections.Concurrent
open System.Reflection
open FSharpPlus
open Microsoft.FSharp.Reflection
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Syntax
open FSharp.Compiler.SyntaxTrivia
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization
open DotnetMetrics.Syntax

// --- reading --------------------------------------------------------------

let private checker = lazy (FSharpChecker.Create ())

// as an application's last file, so one with no module declaration parses
// and in the newest language version, whichever the project sets
let private strict = { FSharpParsingOptions.Default with IsExe = true; LangVersionText = "preview" }

// What the compiler accepts behind a flag: FSharp.Core's inline IL and other
// library-only constructs, and indentation that --strict-indentation- allows.
let private lenient = { strict with CompilingFSharpCore = true; StrictIndentation = Some false }

/// FS0042, "only for use in the F# library": reported even when compiling FSharp.Core.
let private libraryOnly = 42

let private parseErrors (options: FSharpParsingOptions) path source =
    let results =
        checker.Value.ParseFile (path, SourceText.ofString source, { options with SourceFiles = [| path |] })
        |> Async.RunSynchronously
    let errors =
        results.Diagnostics
        |> Array.filter (fun d -> d.Severity = FSharp.Compiler.Diagnostics.FSharpDiagnosticSeverity.Error)
        |> List.ofArray
    results.ParseTree, errors

let private parseTree path source =
    match parseErrors strict path source with
    | tree, [] -> tree
    | _, errors ->
        match parseErrors lenient path source with
        | tree, rest when rest |> List.forall (fun d -> d.ErrorNumber = libraryOnly) -> tree
        | _ ->
            let first = List.head errors
            failwith $"not valid F# at line {first.StartLine}: {first.Message}"

// --- generic traversal ----------------------------------------------------
//
// The syntax tree has hundreds of cases; the walkers name the ones that matter
// to a metric and reach every other expression by reflection, so a construct
// they don't know still has its decisions counted.

let private syntaxNamespace = "FSharp.Compiler.Syntax"

let private readers = ConcurrentDictionary<Type, obj -> obj array> ()

let private skipped =
    [ typeof<range>; typeof<Ident>; typeof<SynType>; typeof<SynConst>; typeof<FSharp.Compiler.Xml.PreXmlDoc>; typeof<SynLongIdent>; typeof<SynAttributeList> ]

let private readerFor (t: Type) : obj -> obj array =
    readers.GetOrAdd (t, Func<Type, obj -> obj array> (fun t ->
        if FSharpType.IsUnion (t, true) then
            let tag = FSharpValue.PreComputeUnionTagReader (t, true)
            let cases = FSharpType.GetUnionCases (t, true) |> Array.map (fun c -> FSharpValue.PreComputeUnionReader (c, true))
            fun o -> cases[tag o] o
        elif FSharpType.IsRecord (t, true) then FSharpValue.PreComputeRecordReader (t, true)
        elif FSharpType.IsTuple t then FSharpValue.PreComputeTupleReader t
        else fun _ -> [||]))

let private generic (t: Type) =
    t.IsGenericType && (let d = t.GetGenericTypeDefinition () in d = typedefof<list<_>> || d = typedefof<option<_>>)

let private worthReadingType: Type -> bool =
    memoizeN (fun t -> not (skipped |> List.exists (fun s -> s.IsAssignableFrom t)) && (generic t || FSharpType.IsTuple t || (t.Namespace = syntaxNamespace)))

let private worthReading (o: obj) = not (isNull o) && worthReadingType (o.GetType ())

/// The values directly under o, the items of its lists in place of the lists.
let private fieldsOf (o: obj) : obj seq =
    seq {
        for field in readerFor (o.GetType ()) o do
            if worthReading field then
                match field with
                | :? System.Collections.IEnumerable as xs when generic (field.GetType ()) ->
                    for x in xs do
                        if worthReading x then yield x
                | _ -> yield field
    }

/// Every value under o, depth first, descending only where go says so. A stack
/// of its own, not recursion: a long list literal nests tens of thousands deep,
/// and nested yield! would pass each value up through every level.
let private everything (go: obj -> bool) (o: obj) : obj seq =
    seq {
        let pending = Collections.Generic.Stack<Collections.Generic.IEnumerator<obj>> ()
        pending.Push ((fieldsOf o).GetEnumerator ())
        while pending.Count > 0 do
            let top = pending.Peek ()
            if top.MoveNext () then
                let x = top.Current
                yield x
                if go x then pending.Push ((fieldsOf x).GetEnumerator ())
            else pending.Pop () |> ignore
    }

/// The expressions directly under o, through anything that isn't an expression.
let private childExprs (o: obj) =
    everything (fun x -> not (x :? SynExpr)) o |> Seq.choose (function :? SynExpr as e -> Some e | _ -> None) |> List.ofSeq

// --- bindings -------------------------------------------------------------

let private headName =
    function
    | SynPat.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some (List.last ids).idText
    | SynPat.Named (ident = SynIdent (ident, _)) -> Some ident.idText
    | _ -> None

let rec private stripTyped =
    function
    | SynExpr.Typed (e, _, _) -> stripTyped e
    | SynExpr.Paren (e, _, _, _) -> stripTyped e
    | e -> e

let private bindingExpr (SynBinding (expr = e)) = e

/// Is it a let!, use! or and!, whose head is a pattern and never a function's?
let private isBangBinding (SynBinding (trivia = trivia)) =
    match trivia.LeadingKeyword with
    | SynLeadingKeyword.LetBang _
    | SynLeadingKeyword.UseBang _
    | SynLeadingKeyword.AndBang _ -> true
    | _ -> false

let private hasArgs (SynBinding (headPat = head; expr = e) as b) =
    match head with
    | _ when isBangBinding b -> false
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _)) -> true
    | _ ->
        match stripTyped e with
        | SynExpr.Lambda _
        | SynExpr.MatchLambda _ -> true
        | _ -> false

let rec private patArity =
    function
    | SynPat.Paren (SynPat.Const (SynConst.Unit, _), _) -> 0
    | SynPat.Const (SynConst.Unit, _) -> 0
    | SynPat.Paren (p, _) -> patArity p
    | SynPat.Typed (p, _, _) -> patArity p
    | SynPat.Tuple (elementPats = ps) -> List.length ps
    | _ -> 1

let private paramCount (SynBinding (headPat = head; expr = e)) =
    match head with
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _ as ps)) -> ps |> List.sumBy patArity
    | _ ->
        match stripTyped e with
        | SynExpr.Lambda (parsedData = Some (pats, _)) -> pats |> List.sumBy patArity
        | SynExpr.MatchLambda _ -> 1
        | _ -> 0

/// A binding's attributes, [<return: X>] included, which the syntax tree has
/// among those on the type it returns.
let private attributesOf (SynBinding (attributes = attrs; valData = SynValData (valInfo = SynValInfo (_, SynArgInfo (attributes = returned))))) =
    let ofReturn (l: SynAttributeList) =
        { l with Attributes = l.Attributes |> List.filter (fun a -> a.Target |> Option.exists (fun t -> t.idText = "return")) }
    attrs @ List.map ofReturn returned

let private attributeNames (b: SynBinding) =
    attributesOf b |> List.collect _.Attributes |> List.map (fun a -> attributeName (a.TypeName.LongIdent |> List.map _.idText |> String.concat "."))

let private isPrivateBinding (SynBinding (accessibility = access; headPat = head)) =
    let patternAccess =
        match head with
        | SynPat.LongIdent (accessibility = a)
        | SynPat.Named (accessibility = a) -> a
        | _ -> None
    match access <|> patternAccess with
    | Some (SynAccess.Private _) -> true
    | _ -> false

let private overrides (SynBinding (valData = SynValData (memberFlags = flags))) = flags |> Option.exists _.IsOverrideOrExplicitImpl

let private isProperty (SynBinding (valData = SynValData (memberFlags = flags))) =
    flags |> Option.exists (fun f ->
        f.MemberKind <> SynMemberKind.Member && f.MemberKind <> SynMemberKind.Constructor && f.MemberKind <> SynMemberKind.ClassConstructor)

// --- expressions ----------------------------------------------------------

let private opName =
    function
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ op ])) -> Some op.idText
    | SynExpr.Ident op -> Some op.idText
    | _ -> None

/// An infix application: its operator's compiled name and its operands.
let private (|Infix|_|) =
    function
    | SynExpr.App (_, false, SynExpr.App (_, true, op, left, _), right, _) -> opName op |> Option.map (fun o -> o, left, right)
    | _ -> None

let private logicalOps = set [ "op_BooleanAnd"; "op_BooleanOr" ]

/// Local function bindings directly in an expression: the named helpers.
let private isHelperBinding b = hasArgs b

let private bindingLead = set [ "let"; "rec"; "and"; "inline"; "private"; "internal"; "public" ]

/// The expressions under e, its helpers' bodies left out.
let private children (e: SynExpr) =
    LargeStack.guard ()
    match e with
    | SynExpr.LetOrUse { Bindings = bs; Body = body } ->
        (bs |> List.filter (isHelperBinding >> not) |> List.map bindingExpr) @ [ body ]
    | SynExpr.Lambda (parsedData = Some (_, body)) -> [ body ]
    | _ -> childExprs e

let private clauseParts (SynMatchClause (whenExpr = guard; resultExpr = result)) = Option.toList guard @ [ result ]
let private clauseGuarded (SynMatchClause (whenExpr = guard)) = Option.isSome guard

let private matchDecisions clauses =
    List.replicate (max 0 (List.length clauses - 1)) "match" @ (clauses |> List.filter clauseGuarded |> List.map (fun _ -> "when"))

/// What own finds in e and every expression under it, its helpers' bodies
/// left out, in one list. Not a list built per level: a long block would copy
/// what its tail found once per statement.
let private gather (own: SynExpr -> 'a list) (e: SynExpr) : 'a list =
    let found = ResizeArray<'a> ()
    let rec walk e =
        found.AddRange (own e)
        children e |> List.iter walk
    walk e
    List.ofSeq found

let private decisions =
    gather (fun e ->
        match e with
        | SynExpr.IfThenElse _ -> [ "if" ]
        | SynExpr.Match (clauses = cs)
        | SynExpr.MatchBang (clauses = cs)
        | SynExpr.MatchLambda (matchClauses = cs) -> matchDecisions cs
        | SynExpr.TryWith (withCases = cs) -> (cs |> List.map (fun _ -> "catch")) @ (cs |> List.filter clauseGuarded |> List.map (fun _ -> "when"))
        | SynExpr.While _
        | SynExpr.WhileBang _ -> [ "while" ]
        | SynExpr.For _
        | SynExpr.ForEach _ -> [ "for" ]
        | Infix ("op_BooleanAnd", _, _) -> [ "&&" ]
        | Infix ("op_BooleanOr", _, _) -> [ "||" ]
        | _ -> [])

let rec private flowOf (parentOp: string option) (e: SynExpr) : Flow =
    let all (xs: SynExpr seq) = xs |> Seq.map (flowOf None) |> Cognitive.sequence
    let clauses cs = cs |> Seq.collect clauseParts |> all
    match e with
    | SynExpr.IfThenElse (ifExpr = c; thenExpr = t; elseExpr = el) ->
        If (flowOf None c, flowOf None t, (match el with Some x -> Else (flowOf None x) | None -> Leaf))
    | SynExpr.Match (expr = x; clauses = cs)
    | SynExpr.MatchBang (expr = x; clauses = cs) -> Seq (flowOf None x, Nest (clauses cs))
    | SynExpr.MatchLambda (matchClauses = cs) -> Deep (Nest (clauses cs))
    | SynExpr.TryWith (tryExpr = t; withCases = cs) -> Seq (flowOf None t, Nest (clauses cs))
    | SynExpr.While _
    | SynExpr.WhileBang _
    | SynExpr.For _
    | SynExpr.ForEach _ -> Nest (all (children e))
    | Infix (op, l, r) when logicalOps.Contains op ->
        let body = Cognitive.sequence [ flowOf (Some op) l; flowOf (Some op) r ]
        if parentOp = Some op then body else Flat body
    | SynExpr.Lambda _
    | SynExpr.ObjExpr _ -> Deep (all (children e))
    | _ -> all (children e)

/// A binding's body as its own: a function bound to a lambda or `function`
/// doesn't nest what it holds. One with parameters returns that lambda, so it does.
let private bodyFlow (SynBinding (headPat = head; expr = e)) =
    match head, stripTyped e with
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _)), _ -> flowOf None e
    | _, (SynExpr.Lambda _ | SynExpr.MatchLambda _ as lambda) ->
        match flowOf None lambda with
        | Deep f -> f
        | f -> f
    | _ -> flowOf None e

let rec private lloc (e: SynExpr) : int =
    let own =
        match e with
        | SynExpr.Sequential _ -> 1
        | SynExpr.LetOrUse { Bindings = bs } -> bs |> List.filter (isHelperBinding >> not) |> List.length
        | SynExpr.Match (clauses = cs)
        | SynExpr.MatchBang (clauses = cs)
        | SynExpr.MatchLambda (matchClauses = cs)
        | SynExpr.TryWith (withCases = cs) -> List.length cs
        | SynExpr.IfThenElse _
        | SynExpr.While _
        | SynExpr.For _
        | SynExpr.ForEach _ -> 1
        | _ -> 0
    own + (children e |> List.sumBy lloc)

/// The helper bindings under e, not those inside them.
let private helpersIn =
    gather (fun e ->
        match e with
        | SynExpr.LetOrUse { Bindings = bs } -> bs |> List.filter isHelperBinding
        | _ -> [])

/// The name o binds, if it is a pattern that binds one.
let private boundName (o: obj) =
    match o with
    | :? SynPat as p ->
        match p with
        | SynPat.Named (ident = SynIdent (ident, _)) -> Some ident.idText
        | SynPat.LongIdent (longDotId = SynLongIdent (id = [ ident ]); argPats = SynArgPats.Pats []) when Char.IsLower ident.idText[0] -> Some ident.idText
        | _ -> None
    | :? SynSimplePat as p ->
        match p with
        | SynSimplePat.Id (ident = ident) -> Some ident.idText
        | _ -> None
    | :? SynExpr as e ->
        match e with
        | SynExpr.For (ident = ident) -> Some ident.idText
        | _ -> None
    | _ -> None

/// Every name o or a pattern under it binds, as locals.
let private boundNames (o: obj) = Seq.append [ o ] (everything (fun _ -> true) o) |> Seq.choose boundName |> Set.ofSeq

/// The types a tree writes, which the traversal skips, outermost only.
let private typesIn (tree: ParsedInput) =
    let rec types (o: obj) =
        match o with
        | :? SynType as t -> [ t ]
        | :? System.Collections.IEnumerable as xs when generic (o.GetType ()) -> [ for x in xs do yield! types x ]
        | _ -> []
    everything (fun _ -> true) tree
    |> Seq.collect (fun o -> readerFor (o.GetType ()) o |> Seq.filter (isNull >> not) |> Seq.collect types)
    |> List.ofSeq

// --- named arguments ------------------------------------------------------
//
// In f (name = value), name is a named argument only if f is a method, a
// constructor or a union case that has a parameter or field so called; given
// to a function it is a comparison, and name refers. The parse tree has no
// types, so f is looked up among what the file declares and what FSharp.Core
// opens. A qualified lowercase name found nowhere is taken for a module's
// function, and any other name found nowhere to name its arguments: a
// label keeps its spelling, so two bodies passing different named arguments
// never count as copies, at the cost of missing copies that compare. Only a
// local's tokens depend on it: any other name keeps its spelling either way.

/// What f in f (name = value) is, and so which names it is passed by name.
type private Callee =
    /// A let-bound value, parameter or FSharp.Core function: no names.
    | Function
    /// A union or exception case: its named fields.
    | UnionCase of fields: Set<string>
    /// A class of the file: its constructors' parameters and settable properties.
    | Constructor of names: Set<string>
    /// A method on a value: any name.
    | Member
    /// Declared in another file or library and not a qualified lowercase name,
    /// or a class whose base is: any name.
    | Unknown

let private takesNamed name =
    function
    | Function -> false
    | UnionCase names
    | Constructor names -> Set.contains name names
    | Member
    | Unknown -> true

let private isModule (t: Type) =
    t.GetCustomAttributes<CompilationMappingAttribute> () |> Seq.exists (fun a -> a.SourceConstructFlags = SourceConstructFlags.Module)

let private sourceName (m: MemberInfo) =
    Option.ofObj (m.GetCustomAttribute<CompilationSourceNameAttribute> ()) |> option _.SourceName m.Name

let private core = typeof<option<int>>.Assembly

/// The namespaces and modules FSharp.Core opens itself.
let private openedByCore = lazy (core.GetCustomAttributes<AutoOpenAttribute> () |> Seq.map _.Path |> Set.ofSeq)

/// Does every F# file see what a type of FSharp.Core's holds by name alone?
let rec private isOpen (t: Type) =
    let rec path (t: Type) = if isNull t.DeclaringType then t.FullName else path t.DeclaringType + "." + t.Name
    openedByCore.Value.Contains (path t)
    || t.IsDefined (typeof<AutoOpenAttribute>, false)
       && (if isNull t.DeclaringType then openedByCore.Value.Contains t.Namespace else isOpen t.DeclaringType)

/// The functions and union cases every F# file sees: those of FSharp.Core's
/// [<AutoOpen>] modules and of the namespaces it opens itself.
let private fsharpCore =
    lazy
        (let types = core.GetExportedTypes ()
         let functions =
             types
             |> Seq.filter (fun t -> isModule t && isOpen t)
             |> Seq.collect (fun m -> m.GetMembers (BindingFlags.Public ||| BindingFlags.Static))
             |> Seq.filter (fun m -> m :? MethodInfo || m :? PropertyInfo)
             |> Seq.map (fun m -> sourceName m, Function)
         // A list's cases are [] and ::, not the Empty and Cons they compile to.
         let cases =
             types
             |> Seq.filter (fun t -> openedByCore.Value.Contains t.Namespace && isNull t.DeclaringType && FSharpType.IsUnion t && t <> typedefof<list<_>>)
             |> Seq.collect FSharpType.GetUnionCases
             |> Seq.map (fun c -> c.Name, UnionCase (c.GetFields () |> Array.map _.Name |> Set.ofArray))
         Seq.append functions cases |> Map.ofSeq)

/// How a function takes its arguments, one at a time.
type private Taking =
    { Count: int
      /// Which of them are functions, from 0.
      Functions: Set<int>
      /// Does its format tell what more it takes, as printfn's does?
      Formats: bool }

/// How the functions of FSharp.Core's modules take theirs: by the module's
/// name and their own, as List.iter, and by theirs alone where every file sees them.
let private coreTaking =
    lazy
        (let isA (generic: Type) (t: Type) =
             t |> Seq.unfold (fun t -> if isNull t then None else Some (t, t.BaseType)) |> Seq.exists (fun t -> t.IsGenericType && t.GetGenericTypeDefinition () = generic)
         let taking (m: MethodInfo) =
             let types = m.GetParameters () |> Array.map _.ParameterType |> List.ofArray
             // compiled, an argument that is a tuple is a parameter for each of its parts
             let sizes =
                 Option.ofObj (m.GetCustomAttribute<CompilationArgumentCountsAttribute> ())
                 |> option (fun counts -> List.ofSeq counts.Counts) (List.replicate types.Length 1)
             let starts = sizes |> List.scan (+) 0
             { Count = sizes.Length
               Functions =
                 List.zip sizes (List.take sizes.Length starts)
                 |> List.indexed
                 |> List.choose (fun (i, (size, start)) -> if size = 1 && isA typedefof<obj -> obj> types[start] then Some i else None)
                 |> Set.ofList
               Formats = types |> List.exists (isA typedefof<PrintfFormat<_, _, _, _>>) }
         let moduleName (t: Type) =
             match Option.ofObj (t.GetCustomAttribute<CompilationRepresentationAttribute> ()) with
             | Some a when a.Flags.HasFlag CompilationRepresentationFlags.ModuleSuffix -> t.Name.Substring (0, t.Name.Length - "Module".Length)
             | _ -> t.Name
         let found = Collections.Generic.Dictionary<string, Taking> ()
         for t in core.GetExportedTypes () do
             if isModule t then
                 for m in t.GetMethods (BindingFlags.Public ||| BindingFlags.Static) do
                     // sum$W is sum given the operators it uses, which no code names
                     if m.DeclaringType = t && not (m.Name.EndsWith "$W") then
                         found[moduleName t + "." + sourceName m] <- taking m
                         if isOpen t then found[sourceName m] <- taking m
         found)

/// A class's constructor parameters and settable properties, across its
/// augmentations, and whether it inherits members not read here.
type private ClassNames = { Names: Set<string>; Constructible: bool; Inherits: bool }

/// What a module-level declaration of the file is.
type private Declaration =
    | DeclaredFunction
    | DeclaredCase of fields: Set<string>
    /// Its names are in Declared.Classes under this name, augmentations included.
    | DeclaredClass of name: string
    /// A class declared elsewhere, which the file augments by a longer name.
    | AugmentedClass

/// What the file's names are, from its declarations.
type private Declared =
    { Values: Collections.Generic.HashSet<string>
      Cases: Collections.Generic.Dictionary<string, Set<string>>
      Classes: Collections.Generic.Dictionary<string, ClassNames>
      /// Module-level declarations by their name, each with its path through
      /// namespaces, modules and types, innermost first, the name included.
      Qualified: Collections.Generic.IReadOnlyDictionary<string, (string list * Declaration) list> }

let private memberKindOf (SynBinding (valData = SynValData (memberFlags = flags))) = flags |> Option.map _.MemberKind

let private classNames (members: SynMemberDefn list) =
    let headArgs (SynBinding (headPat = head)) =
        match head with
        | SynPat.LongIdent (argPats = args) -> boundNames args
        | _ -> Set.empty
    let propertyName (SynBinding (headPat = head)) =
        match head with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Set.singleton (List.last ids).idText
        | _ -> Set.empty
    let settable =
        function
        | SynMemberKind.PropertySet
        | SynMemberKind.PropertyGetSet -> true
        | _ -> false
    members
    |> List.fold
        (fun c m ->
            match m with
            | SynMemberDefn.ImplicitCtor (ctorArgs = args) -> { c with Names = c.Names + boundNames args; Constructible = true }
            | SynMemberDefn.Member (b, _) when memberKindOf b = Some SynMemberKind.Constructor -> { c with Names = c.Names + headArgs b; Constructible = true }
            | SynMemberDefn.Member (b, _) when memberKindOf b |> Option.exists settable -> { c with Names = c.Names + propertyName b }
            | SynMemberDefn.GetSetMember (memberDefnForSet = Some b) -> { c with Names = c.Names + propertyName b }
            | SynMemberDefn.AutoProperty (ident = ident; propKind = kind) when settable kind -> { c with Names = c.Names.Add ident.idText }
            | SynMemberDefn.ImplicitInherit _
            | SynMemberDefn.Inherit _ -> { c with Inherits = true }
            | _ -> c)
        { Names = Set.empty; Constructible = false; Inherits = false }

let private caseName (SynUnionCase (ident = SynIdent (name, _))) = name.idText

let private caseFields (SynUnionCase (caseType = kind)) =
    match kind with
    | SynUnionCaseKind.Fields fs -> fs |> List.choose (fun (SynField (idOpt = id)) -> id |> Option.map _.idText) |> Set.ofList
    | SynUnionCaseKind.FullType _ -> Set.empty

let private reversedNames (ids: Ident list) = ids |> List.rev |> List.map _.idText

let private opensItself (attributes: SynAttributes) =
    attributes
    |> List.collect _.Attributes
    |> List.exists (fun a ->
        let (SynLongIdent (id = ids)) = a.TypeName
        let name = (List.last ids).idText
        name = "AutoOpen" || name = "AutoOpenAttribute")

/// The paths a module of these attributes and reversed name goes by within
/// enclosing: its own and, if it is AutoOpen, those around it. AutoOpen modules
/// within each other double them, so only the first few count.
let private pathsOf (enclosing: string list list) attributes (reversed: string list) =
    let own = enclosing |> List.map (fun e -> reversed @ e)
    if opensItself attributes then own @ enclosing |> List.distinct |> List.truncate 8 else own

/// The functions, union and exception cases and types declared at module level
/// under ds, each under its paths from the file's top, innermost first. A union
/// case is under its type and, as it is in scope without it, under its module.
/// A type augmented by a longer name is under that name too.
let rec private qualifiedIn (enclosing: string list list) (ds: SynModuleDecl list) : (string list * Declaration) seq =
    let under names declaration = enclosing |> Seq.map (fun e -> names @ e, declaration)
    seq {
        LargeStack.guard ()
        for d in ds do
            match d with
            | SynModuleDecl.Let (bindings = bs) ->
                for SynBinding (headPat = head) in bs do
                    match head with
                    | SynPat.LongIdent (longDotId = SynLongIdent (id = [ name ]))
                    | SynPat.Named (ident = SynIdent (name, _)) -> yield! under [ name.idText ] DeclaredFunction
                    | _ -> ()
            | SynModuleDecl.Types (typeDefns = ts) ->
                for SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr) in ts do
                    let name = (List.last ids).idText
                    yield! under [ name ] (DeclaredClass name)
                    if ids.Length > 1 then yield reversedNames ids, AugmentedClass
                    match repr with
                    | SynTypeDefnRepr.Simple (simpleRepr = SynTypeDefnSimpleRepr.Union (unionCases = cases)) ->
                        for c in cases do
                            yield! under [ caseName c; name ] (DeclaredCase (caseFields c))
                            yield! under [ caseName c ] (DeclaredCase (caseFields c))
                    | _ -> ()
            | SynModuleDecl.Exception (exnDefn = SynExceptionDefn (exnRepr = SynExceptionDefnRepr (caseName = c))) ->
                yield! under [ caseName c ] (DeclaredCase (caseFields c))
            | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (attributes = attributes; longId = ids); decls = inner) ->
                yield! qualifiedIn (pathsOf enclosing attributes (reversedNames ids)) inner
            | SynModuleDecl.NamespaceFragment part -> yield! qualifiedUnder part
            | _ -> ()
    }

/// A file's top module or namespace. An AutoOpen module's last name is its own.
and private qualifiedUnder (SynModuleOrNamespace (longId = ids; decls = ds; attribs = attributes)) =
    match reversedNames ids with
    | name :: around -> qualifiedIn (pathsOf [ around ] attributes [ name ]) ds
    | [] -> qualifiedIn [ [] ] ds

let private qualifiedDeclarations (tree: ParsedInput) =
    match tree with
    | ParsedInput.ImplFile file -> file.Contents |> Seq.collect qualifiedUnder |> List.ofSeq
    | ParsedInput.SigFile _ -> []

/// A module's name with its path from the file's top, or an abbreviation's with
/// the path it stands for, seen from its end to the end of the module around it.
type private ModuleName = { Name: string; Path: string list; Abbreviates: bool; Range: range; ScopeEnd: pos }

let rec private moduleNamesIn (around: string list) (ds: SynModuleDecl list) : ModuleName seq =
    seq {
        LargeStack.guard ()
        match List.tryLast ds with
        | None -> ()
        | Some last ->
            let named (d: SynModuleDecl) name path abbreviates = { Name = name; Path = path; Abbreviates = abbreviates; Range = d.Range; ScopeEnd = last.Range.End }
            for d in ds do
                match d with
                | SynModuleDecl.ModuleAbbrev (ident = name; longId = ids) -> named d name.idText (ids |> List.map _.idText) true
                | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (longId = ids); decls = inner) when not ids.IsEmpty ->
                    let path = around @ List.map (fun (i: Ident) -> i.idText) ids
                    yield! moduleNamesIn path inner
                    named d (List.last ids).idText path false
                | SynModuleDecl.NamespaceFragment part -> yield! moduleNamesUnder part
                | _ -> ()
    }

and private moduleNamesUnder (SynModuleOrNamespace (longId = ids; decls = ds)) = moduleNamesIn (ids |> List.map _.idText) ds

/// The names of a file's modules and abbreviations, the last to end first.
let private moduleNames (tree: ParsedInput) =
    match tree with
    | ParsedInput.ImplFile file ->
        file.Contents
        |> Seq.collect moduleNamesUnder
        |> Seq.rev
        |> List.ofSeq
        |> List.groupBy _.Name
        |> readOnlyDict
    | ParsedInput.SigFile _ -> readOnlyDict []

/// Where a path that a name may stand for leads.
type private Leads =
    /// Into a module of this file in scope.
    | Here
    /// Past this file's modules of that name, if they lack what it names.
    | Past
    /// Out of this file's modules.
    | Elsewhere

/// What a path used at a position may stand for: F# tries each module of its
/// first name in scope, the nearest first, then those opened, which only an
/// abbreviation hides. Take a few only, as names abbreviated anew double them.
let rec private writtenOut (known: Collections.Generic.IReadOnlyDictionary<string, ModuleName list>) (at: pos) (path: string list) : struct (string list * Leads) seq =
    seq {
        LargeStack.guard ()
        let inScope =
            IReadOnlyDictionary.tryGetValue (List.head path) known
            |> option (List.filter (fun m -> Position.posGeq at m.Range.End && Position.posGeq m.ScopeEnd at)) []
        for m in inScope do
            let full = m.Path @ List.tail path
            if m.Abbreviates then yield! writtenOut known m.Range.Start full else struct (full, Here)
        if not (inScope |> List.exists _.Abbreviates) then struct (path, (if inScope.IsEmpty then Elsewhere else Past))
    }

let private byName (declarations: (string list * Declaration) list) = declarations |> List.groupBy (fst >> List.head) |> readOnlyDict

/// Adds what o declares to d: a value (any name bound anywhere, scopes aside),
/// a union or exception case, or a class.
let private declare (d: Declared) (o: obj) =
    boundName o |> Option.iter (d.Values.Add >> ignore)
    match o with
    | :? SynBinding as b ->
        match b, memberKindOf b with
        | SynBinding (headPat = SynPat.LongIdent (longDotId = SynLongIdent (id = [ name ]))), None when not (isBangBinding b) -> d.Values.Add name.idText |> ignore
        | SynBinding (headPat = SynPat.LongIdent (longDotId = SynLongIdent (id = [ self; _ ]))), Some _ -> d.Values.Add self.idText |> ignore
        | _ -> ()
    | :? SynMemberDefn as m ->
        match m with
        | SynMemberDefn.ImplicitCtor (selfIdentifier = Some self) -> d.Values.Add self.idText |> ignore
        | _ -> ()
    | :? SynUnionCase as c -> d.Cases[caseName c] <- caseFields c
    | :? SynTypeDefn as t ->
        let (SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr; members = ms; implicitConstructor = ctor)) = t
        let own =
            match repr with
            | SynTypeDefnRepr.ObjectModel (members = rms) -> rms
            | _ -> []
        let c = classNames (Option.toList ctor @ own @ ms)
        let name = (List.last ids).idText
        d.Classes[name] <-
            match d.Classes.TryGetValue name with
            | true, was -> { Names = was.Names + c.Names; Constructible = was.Constructible || c.Constructible; Inherits = was.Inherits || c.Inherits }
            | _ -> c
    | _ -> ()

let private classCallee (d: Declared) name =
    match d.Classes.TryGetValue name with
    | true, c when c.Constructible && not c.Inherits -> Constructor c.Names
    | _ -> Unknown

/// What a name applied to a parenthesis refers to: the file's own union
/// cases, values and classes first, then FSharp.Core's.
let private calleeNamed (d: Declared) name =
    match d.Cases.TryGetValue name with
    | true, fields -> UnionCase fields
    | _ when d.Values.Contains name -> Function
    | _ when d.Classes.ContainsKey name -> classCallee d name
    | _ -> fsharpCore.Value |> Map.tryFind name |> Option.defaultValue Unknown

/// What a qualified name the file doesn't declare is taken for: a lowercase
/// name, such as List.contains or Expect.isTrue, for a module's curried
/// function, and a PascalCase one for a method, which takes any name.
let private undeclaredCallee (name: string) = if Char.IsLower name[0] then Function else Unknown

/// The module-level declarations whose path ends with a qualified name, given
/// innermost first.
let private declaredUnder (qualified: Collections.Generic.IReadOnlyDictionary<string, (string list * Declaration) list>) (reversed: string list) =
    IReadOnlyDictionary.tryGetValue (List.head reversed) qualified
    |> option (List.filter (fun (path, _) -> List.length path >= reversed.Length && List.truncate reversed.Length path = reversed)) []

let private declaredAt (d: Declared) reversed = declaredUnder d.Qualified reversed |> List.map snd

let private declaredClass (d: Declared) found =
    found |> List.tryPick (function DeclaredClass name -> Some (classCallee d name) | _ -> None)

/// What a qualified name refers to among the file's declarations whose path
/// ends with it, by the same precedence as calleeNamed's, else by its case.
let private qualifiedCallee (d: Declared) (reversed: string list) =
    let found = declaredAt d reversed
    List.tryPick (function DeclaredCase fields -> Some (UnionCase fields) | _ -> None) found
    <|> (if List.contains DeclaredFunction found then Some Function else None)
    <|> declaredClass d found
    |> Option.defaultWith (fun () -> undeclaredCallee (List.head reversed))

let rec private calleeOf (d: Declared) (f: SynExpr) =
    match f with
    | SynExpr.TypeApp (expr = e) -> calleeOf d e
    | SynExpr.Ident name
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ name ])) -> calleeNamed d name.idText
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = receiver :: _ :: _ as ids)) ->
        if d.Values.Contains receiver.idText then Member else qualifiedCallee d (reversedNames ids)
    | SynExpr.DotGet _ -> Member
    | _ -> Function

let rec private typePath =
    function
    | SynType.App (typeName = t) -> typePath t
    | SynType.LongIdent (SynLongIdent (id = ids)) -> ids
    | _ -> []

/// What `new T(...)` constructs: a class of the file by its name, or, when T
/// is qualified, only one declared under a path ending with T's.
let private constructed (d: Declared) (t: SynType) =
    match typePath t with
    | [] -> Unknown
    | [ name ] -> classCallee d name.idText
    | ids -> declaredClass d (declaredAt d (reversedNames ids)) |> Option.defaultValue Unknown

let startPosition (r: range) =
    { SourcePosition.Line = r.StartLine; SourcePosition.Column = r.StartColumn + 1 }

let private sourceSpan (r: range) =
    { SourceSpan.Start = startPosition r
      SourceSpan.End = { SourcePosition.Line = r.EndLine; SourcePosition.Column = r.EndColumn + 1 } }

/// The names that label rather than refer: where record and anonymous record
/// fields start, and where each name of an argument `name = value` starts with
/// whether the callee takes it for a named argument rather than a comparison.
/// One pass reads the file's declarations and its calls; the calls are told
/// apart after.
let private namesIn (tree: ParsedInput) =
    let declared =
        { Values = Collections.Generic.HashSet [ "base" ]
          Cases = Collections.Generic.Dictionary ()
          Classes = Collections.Generic.Dictionary ()
          Qualified = byName (qualifiedDeclarations tree) }
    let at (i: Ident) = startPosition i.idRange
    let fields = Collections.Generic.HashSet<SourcePosition> ()
    let calls = ResizeArray<(Declared -> Callee) * SynExpr> ()
    for o in everything (fun _ -> true) tree do
        declare declared o
        match o with
        | :? SynExprRecordField as f ->
            let (SynExprRecordField (fieldName = (SynLongIdent (id = ids), _))) = f
            ids |> List.iter (at >> fields.Add >> ignore)
        | :? NamePatPairField as f ->
            let (NamePatPairField (fieldName = SynLongIdent (id = ids))) = f
            ids |> List.iter (at >> fields.Add >> ignore)
        | :? SynExpr as e ->
            match e with
            | SynExpr.App (isInfix = false; funcExpr = f; argExpr = SynExpr.Paren (expr = args)) -> calls.Add ((fun d -> calleeOf d f), args)
            | SynExpr.New (targetType = t; expr = SynExpr.Paren (expr = args)) ->
                calls.Add ((fun d -> constructed d t), args)
            | SynExpr.AnonRecd (recordFields = fs) -> fs |> List.iter (fun (SynLongIdent (id = ids), _, _) -> ids |> List.iter (at >> fields.Add >> ignore))
            | _ -> ()
        | _ -> ()
    let arguments =
        [ for callee, args in calls do
              let arguments =
                  match args with
                  | SynExpr.Tuple (exprs = es) -> es
                  | e -> [ e ]
              let names = arguments |> List.choose (function Infix ("op_Equality", SynExpr.Ident name, _) -> Some name | _ -> None)
              if not names.IsEmpty then
                  let callee = callee declared
                  for name in names do
                      at name, takesNamed name.idText callee ]
    fields, arguments

/// Where each name of an argument `name = value` starts, and whether syntax
/// takes it for a named argument rather than a comparison.
let namedArgumentGuesses (tree: ParsedInput) = snd (namesIn tree)

/// Where the names that label rather than refer start: record and anonymous
/// record fields, and named arguments, which read like comparisons, as the
/// type check settled them or else as syntax guesses.
let private labelsIn (resolved: Resolved) (tree: ParsedInput) =
    let fields, arguments = namesIn tree
    let named = arguments |> List.filter (fun (place, guess) -> resolved |> Resolved.about NamedArgument place (fun () -> guess)) |> List.map fst
    Set.union (Set.ofSeq fields) (Set.ofList named)

/// Names that read as applications but are worked out by the compiler.
let private compileTime = set [ "nameof"; "typeof"; "typedefof"; "sizeof"; "defaultof" ]

/// The FSharp.Core modules that hold them.
let private compileTimeModules = set [ "Operators"; "Unchecked" ]

/// What a path from the top starts with: the keyword, as the parser gives it.
let private isGlobal name = name = "global" || name = "`global`"

let private withoutGlobal (path: string list) = if isGlobal (List.head path) then List.tail path else path

/// Is it a path to a name in one of them, however much of it is left out? A
/// path from the top leaves out Microsoft at most.
let private isInFSharpCore (path: string list) =
    let whole = [ [ "Core"; "FSharp" ]; [ "Core"; "FSharp"; "Microsoft" ] ]
    let fromTop = isGlobal (List.head path)
    match List.rev (withoutGlobal path) with
    | _ :: holder :: around ->
        compileTimeModules.Contains holder && List.contains around (if fromTop then whole else [] :: [ "Core" ] :: whole)
    | _ -> false

/// The operators of .NET, by what follows op_ in their names, that F# has no symbol for.
let private otherOperators =
    set [ "Explicit"; "Implicit"; "True"; "False"; "Increment"; "Decrement"; "OnesComplement"; "SignedRightShift"; "UnsignedRightShift"
          "UnsignedLeftShift"; "Multiplication"; "LogicalAnd"; "LogicalOr"; "Assign"; "Comma"; "AddressOf"; "PointerDereference"; "MemberSelection"
          "PointerToMemberSelection"; "Exponent"; "Like"; "IntegerDivision"; "Concatenate"; "Nil"; "Range"; "RangeStep" ]

/// Is it an operator's compiled name, as op_Addition, op_CheckedExplicit or op_AdditionAssignment?
let private isOperator (name: string) =
    let without (affix: string) (rest: string) =
        if affix = "Checked" && rest.StartsWith affix then rest.Substring affix.Length
        elif affix = "Assignment" && rest.EndsWith affix then rest.Substring (0, rest.Length - affix.Length)
        else rest
    name.StartsWith "op_"
    && (PrettyNaming.IsLogicalOpName name
        || (let plain = name.Substring 3 |> without "Checked" |> without "Assignment"
            otherOperators.Contains plain || PrettyNaming.IsLogicalOpName ("op_" + plain)))

/// The types C# and VB name by keyword, which stay as written there.
let private primitiveTypes =
    set [ "bool"; "byte"; "sbyte"; "char"; "decimal"; "double"; "float"; "float32"; "single"; "int"; "int8"; "uint8"; "int16"; "uint16"
          "int32"; "uint32"; "uint"; "int64"; "uint64"; "nativeint"; "unativeint"; "obj"; "string"; "unit"; "void" ]

/// What the names that say something other than a value say: labelsIn's
/// label; an application's function is a call; a type is a type name, and
/// the namespaces and containing types before it labels. An application of a
/// type the file declares, as Fish(...) or, where Sea declares it,
/// Sea.Fish(...), constructs it, but x.Fish(...) calls a member of a value,
/// whatever the case of either; xs[0] indexes, and operators and builders, as
/// async { }, are written as they are. isValue tells whether a name is bound
/// to a value there, class and module-level ones aside.
let private nameUsesIn (isValue: Ident -> bool) (labels: Set<SourcePosition>) (tree: ParsedInput) =
    let uses = NameUses ()
    for pos in labels do addUse uses pos NameUse.Label
    let mark said (i: Ident) = addUse uses (startPosition i.idRange) said
    let typeName (SynLongIdent (id = ids)) =
        ids |> List.iteri (fun k i ->
            mark (if k = ids.Length - 1 && not (primitiveTypes.Contains i.idText) then NameUse.TypeName else NameUse.Label) i)
    let rec markType (t: SynType) =
        LargeStack.guard ()
        match t with
        | SynType.LongIdent name -> typeName name
        | SynType.App (typeName = t; typeArgs = args) ->
            markType t
            List.iter markType args
        | SynType.LongIdentApp (typeName = t; longDotId = name; typeArgs = args) ->
            markType t
            typeName name
            List.iter markType args
        | SynType.Tuple (path = segments) ->
            for segment in segments do
                match segment with
                | SynTupleTypeSegment.Type t -> markType t
                | _ -> ()
        | SynType.AnonRecd (fields = fs) -> for _, t in fs do markType t
        | SynType.Fun (argType = a; returnType = r) ->
            markType a
            markType r
        | SynType.Array (elementType = t)
        | SynType.Paren (innerType = t)
        | SynType.HashConstraint (innerType = t)
        | SynType.WithNull (innerType = t)
        | SynType.WithGlobalConstraints (typeName = t) -> markType t
        | _ -> ()
    typesIn tree |> List.iter markType
    let declared = Collections.Generic.HashSet<string> ()
    // each name applied, with the path it is reached by, itself included
    let applied = ResizeArray<struct (Ident * Ident list)> ()
    let qualified = lazy (byName (qualifiedDeclarations tree))
    let modules = lazy (moduleNames tree)
    let declaredUnder path = declaredUnder qualified.Value (List.rev path)
    // what a path stands for, and where that leads: the nearest candidate that
    // this file declares or, as it may be declared there, that leads out of it
    let resolve (path: Ident list) =
        let candidates =
            writtenOut modules.Value path.Head.idRange.Start (path |> List.map _.idText)
            |> Seq.truncate 8
            |> Seq.cache
        candidates
        |> Seq.tryFind (fun struct (names, leads) -> leads = Elsewhere || not (List.isEmpty (declaredUnder (withoutGlobal names))))
        |> Option.defaultWith (fun () -> Seq.last candidates)
    // a function hides a type of its whole path, but only from a qualified name:
    // which one a bare name reaches depends on their order, and is taken for the type
    let namesType path =
        let found = declaredUnder path
        let functions = found |> List.choose (function path, DeclaredFunction -> Some path | _ -> None)
        found |> List.exists (function path, (DeclaredClass _ | AugmentedClass) -> not (List.contains path functions) | _ -> false)
    let constructs (i: Ident) (path: Ident list) =
        declared.Contains i.idText
        && match path with
           | [] -> false
           | first :: _ when isValue first -> false
           | [ _ ] -> true
           | _ -> (let struct (names, _) = resolve path in namesType (withoutGlobal names))
    // s.nameof x calls a member, though nameof x and Operators.nameof x don't
    let isCompileTime (i: Ident) (path: Ident list) =
        compileTime.Contains i.idText
        && match path with
           | [] -> false
           | first :: _ when isValue first -> false
           | [ _ ] -> true
           | _ -> (let struct (names, leads) = resolve path in leads <> Here && isInFSharpCore names)
    let rec call f =
        match f with
        | SynExpr.Ident i -> applied.Add (struct (i, [ i ]))
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> applied.Add (struct (List.last ids, ids))
        | SynExpr.DotGet (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> applied.Add (struct (List.last ids, []))
        | SynExpr.TypeApp (expr = inner)
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner) -> call inner
        | _ -> ()
    for o in everything (fun _ -> true) tree do
        match o with
        | :? SynTypeDefn as t ->
            match t with
            // a record has no constructor: its name applied is a function's
            | SynTypeDefn (typeRepr = SynTypeDefnRepr.Simple (simpleRepr = SynTypeDefnSimpleRepr.Record _)) -> ()
            | SynTypeDefn (typeInfo = SynComponentInfo (longId = ids)) -> if not ids.IsEmpty then declared.Add (List.last ids).idText |> ignore
        | :? SynExpr as e ->
            match e with
            | SynExpr.App (flag = ExprAtomicFlag.Atomic; isInfix = false; argExpr = SynExpr.ArrayOrListComputed _) -> ()
            | SynExpr.App (isInfix = false; funcExpr = SynExpr.Paren _ as f; argExpr = (SynExpr.ArrayOrListComputed _ | SynExpr.ArrayOrList _) as index)
                when index.Range.Start = f.Range.End -> ()
            | SynExpr.App (isInfix = false; argExpr = SynExpr.ComputationExpr _) -> ()
            | Infix (("op_PipeRight" | "op_PipeRight2" | "op_PipeRight3"), _, f)
            | Infix (("op_PipeLeft" | "op_PipeLeft2" | "op_PipeLeft3"), f, _) -> call f
            | SynExpr.App (isInfix = false; funcExpr = f) -> call f
            | _ -> ()
        | _ -> ()
    for struct (i, path) in applied do
        if constructs i path then mark NameUse.Constructor i
        elif not (isCompileTime i path || isOperator i.idText) then mark NameUse.Call i
    uses

// --- tokens ---------------------------------------------------------------

let private closingTokens = set [ ")"; "]"; "}"; "|]"; "|}"; ">]"; ","; ";" ]

/// Keywords that compute rather than direct; openers, match arms,
/// annotations, wildcards, and the option and result cases, which don't.
let private structure =
    structural
        (set [ "new"; "upcast"; "downcast" ])
        (set [ "("; "["; "{"; "[|"; "{|"; "[<"; "|"; "->"; ":"; "_"; "Some"; "None"; "ValueSome"; "ValueNone"; "Ok"; "Error" ])

type private Lexeme = { Token: Token; Class: FSharpTokenCharKind; EndColumn: int }

let private lex path (lines: string array) =
    let tokenizer = FSharpSourceTokenizer ([], Some path, None, None)
    let mutable state = FSharpTokenizerLexState.Initial
    [ for i in 0 .. lines.Length - 1 do
          let line = lines[i]
          let lt = tokenizer.CreateLineTokenizer line
          let mutable go = true
          while go do
              match lt.ScanToken state with
              | Some info, next ->
                  state <- next
                  let right = min info.RightColumn (line.Length - 1)
                  let text = if info.LeftColumn <= right then line.Substring (info.LeftColumn, right - info.LeftColumn + 1) else ""
                  let kind =
                      match info.CharClass with
                      | FSharpTokenCharKind.Identifier -> Some Identifier
                      | FSharpTokenCharKind.String -> Some StringLiteral
                      | FSharpTokenCharKind.Literal -> Some Literal
                      | FSharpTokenCharKind.Keyword when text = "true" || text = "false" || text = "null" -> Some Literal
                      | FSharpTokenCharKind.Keyword -> Some Keyword
                      | FSharpTokenCharKind.Operator
                      | FSharpTokenCharKind.Delimiter
                      | FSharpTokenCharKind.Default
                      | FSharpTokenCharKind.Text -> Some (if closingTokens.Contains text then Closing else Operator)
                      | _ -> None
                  let token =
                      { Kind = defaultArg kind Operator
                        Text = text
                        Line = i + 1
                        Column = info.LeftColumn + 1 }
                  // The tokenizer reads `1..n` as `1..` and `n`, but `1 .. n` as `1`, `..` and `n`.
                  if text.Length > 2 && text.EndsWith ".." && Char.IsDigit text[0] then
                      let number = text.Substring (0, text.Length - 2)
                      yield { Token = { token with Kind = Literal; Text = number }; Class = FSharpTokenCharKind.Literal; EndColumn = token.Column + number.Length - 1 }
                      yield { Token = { token with Kind = Operator; Text = ".."; Column = token.Column + number.Length }; Class = FSharpTokenCharKind.Operator; EndColumn = right + 1 }
                  elif text <> "" then yield { Token = token; Class = info.CharClass; EndColumn = right + 1 }
              | None, next ->
                  state <- next
                  go <- false ]

let private isComment (l: Lexeme) =
    l.Class = FSharpTokenCharKind.LineComment || l.Class = FSharpTokenCharKind.Comment

let private isCode (l: Lexeme) = not (isComment l) && l.Class <> FSharpTokenCharKind.WhiteSpace

let private inRange (r: range) (t: Token) =
    (t.Line > r.StartLine || t.Line = r.StartLine && t.Column - 1 >= r.StartColumn)
    && (t.Line < r.EndLine || t.Line = r.EndLine && t.Column - 1 < r.EndColumn)

/// The tokens of code, in order by line, that are in r.
let private rangeTokens (code: Token array) (r: range) =
    seq {
        let mutable i = firstNotBefore _.Line code r.StartLine
        while i < code.Length && code[i].Line <= r.EndLine do
            if inRange r code[i] then yield code[i]
            i <- i + 1
    }

let private tokensIn code r keep = rangeTokens code r |> Seq.filter keep |> List.ofSeq

// --- units ----------------------------------------------------------------

let private pending = TestStatus.Pending { Reason = None }

/// What an Expecto or Fuchu function makes of a test written as a value.
type private Form =
    /// A test, which argument is its label, whether FsCheck checks what it
    /// returns, and whether it is pending.
    | Case of label: int * kind: TestKind * status: TestStatus
    /// A testList, and whether it is pending.
    | Group of status: TestStatus
    /// testSequenced: what it wraps keeps its name.
    | Sequenced

/// A test framework that writes tests as values: the module its functions
/// sit in, the text its runner joins labels with, and its forms by name.
type private ValueTests =
    { Module: string
      Joiner: string
      Forms: Map<string, Form>
      /// What else makes tests, though none are read from it.
      Others: Set<string> }

let private testTypes = [ "TestCase"; "TestList"; "TestLabel"; "TestCaseBuilder" ]

let private expecto =
    let cases =
        [ "test", 0, TestKind.Example; "testAsync", 0, TestKind.Example; "testTask", 0, TestKind.Example
          "testCase", 0, TestKind.Example; "testCaseAsync", 0, TestKind.Example; "testCaseTask", 0, TestKind.Example
          "testProperty", 0, TestKind.Property; "testPropertyWithConfig", 1, TestKind.Property; "testPropertyWithConfigs", 2, TestKind.Property ]
    { Module = "Expecto"
      Joiner = "."
      Forms =
        Map.ofList
            [ for name, label, kind in cases do
                  yield name, Case (label, kind, TestStatus.Active)
                  yield "f" + name, Case (label, kind, TestStatus.Active)
                  yield "p" + name, Case (label, kind, pending)
              yield "testList", Group TestStatus.Active
              yield "ftestList", Group TestStatus.Active
              yield "ptestList", Group pending
              yield "testSequenced", Sequenced ]
      Others =
        set
            [ yield! testTypes
              yield! [ "TestAsyncBuilder"; "TestTaskBuilder"; "testFixture"; "testFixtureAsync"; "testFixtureTask"; "testParam"; "testLabel"; "testSequencedGroup" ]
              for name in [ "testCaseWithCancel"; "testTheory"; "testTheoryAsync"; "testTheoryTask" ] do
                  yield name
                  yield "f" + name
                  yield "p" + name ] }

let private fuchu =
    { Module = "Fuchu"
      Joiner = "/"
      Forms =
        Map.ofList
            [ "test", Case (0, TestKind.Example, TestStatus.Active)
              "testCase", Case (0, TestKind.Example, TestStatus.Active)
              "testProperty", Case (0, TestKind.Property, TestStatus.Active)
              "testPropertyWithConfig", Case (1, TestKind.Property, TestStatus.Active)
              "testList", Group TestStatus.Active ]
      Others = set (testTypes @ [ "testFixture"; "testParam"; "testLabel" ]) }

/// The modules and namespaces declarations open, in order, those in nested modules included.
let rec private opened (ds: SynModuleDecl list) : string seq =
    seq {
        LargeStack.guard ()
        for d in ds do
            match d with
            | SynModuleDecl.Open (SynOpenDeclTarget.ModuleOrNamespace (SynLongIdent (id = ids), _), _) ->
                yield ids |> List.map _.idText |> String.concat "."
            | SynModuleDecl.NestedModule (decls = inner)
            | SynModuleDecl.NamespaceFragment (SynModuleOrNamespace (decls = inner)) -> yield! opened inner
            | _ -> ()
    }

/// The framework a file's [<Tests>] values are read for: the first one it opens.
let private valueTestsIn (tree: ParsedInput) =
    match tree with
    | ParsedInput.ImplFile file ->
        file.Contents
        |> Seq.collect (fun (SynModuleOrNamespace (decls = ds)) -> opened ds)
        |> Seq.tryPick (fun m -> [ expecto; fuchu ] |> List.tryFind (fun v -> v.Module = m))
    | ParsedInput.SigFile _ -> None

/// The fields of a type, by how code reaches them.
type private FieldScope =
    { /// Namespace, modules and type, with how many type parameters it takes.
      Owner: string
      /// Reached by an unqualified name.
      Bare: Set<string>
      /// Reached through a self identifier.
      Qualified: Set<string> }

module private FieldScope =
    let empty = { Owner = ""; Bare = Set.empty; Qualified = Set.empty }

/// What a name declared other than as a field stands for.
type private Bound =
    /// The instance of the type around it.
    | Instance
    | Another
    | LocalFunction

/// What stands at a place, by the innermost of the ranges around it, of two
/// alike the later. Each range knows the nearest one before it that may still
/// be open where it starts, so a lookup passes only ranges around it.
type private Spans<'t> (items: (range * 't) seq) =
    let at line column = (int64 line <<< 32) ||| int64 column
    let sorted =
        items
        |> Seq.map (fun (r, x) -> struct (at r.StartLine r.StartColumn, at r.EndLine r.EndColumn, x))
        |> List.ofSeq
        |> List.sortWith (fun (struct (s, e, _)) (struct (t, f, _)) -> if s <> t then compare s t else compare f e) // stable, unlike Array's
        |> Array.ofList
    let before = Array.create sorted.Length -1
    do
        for i in 1 .. sorted.Length - 1 do
            let struct (start, _, _) = sorted[i]
            let mutable k = i - 1
            while k >= 0 && (let struct (_, stop, _) = sorted[k] in stop <= start) do k <- before[k]
            before[i] <- k
    let around (line: int) (column: int) =
        let place = at line (column - 1)
        let mutable low, high = 0, sorted.Length
        while low < high do
            let mid = (low + high) / 2
            let struct (start, _, _) = sorted[mid]
            if start <= place then low <- mid + 1 else high <- mid
        let mutable k = low - 1
        while k >= 0 && (let struct (_, stop, _) = sorted[k] in stop <= place) do k <- before[k]
        if k < 0 then None else Some sorted[k]
    /// Line and column are a token's, both from 1.
    member _.At (position: SourcePosition) = around position.Line position.Column |> Option.map (fun (struct (_, _, x)) -> x)
    /// Does the range that tells what stands at a place lie within r?
    member _.IsWithin (r: range, position: SourcePosition) =
        around position.Line position.Column
        |> Option.exists (fun (struct (start, stop, _)) -> start >= at r.StartLine r.StartColumn && stop <= at r.EndLine r.EndColumn)

/// Where each name declared other than as a field is visible.
type private Binders = Collections.Generic.Dictionary<string, Spans<Bound>>

/// The name o binds itself. Where its pattern must match, as an argument
/// does, a capitalized name is no union case.
let private nameBound mustMatch (o: obj) =
    match o with
    | :? SynPat as p ->
        match p with
        | SynPat.OptionalVal (ident, _) -> Some ident.idText
        | SynPat.LongIdent (longDotId = SynLongIdent (id = [ ident ]); argPats = SynArgPats.Pats []) when mustMatch -> Some ident.idText
        | _ -> boundName o
    | _ -> boundName o

/// Every name p binds, p's own included.
let private patternNames mustMatch (p: SynPat) =
    Seq.append [ box p ] (everything (fun _ -> true) p) |> Seq.choose (nameBound mustMatch)

/// The patterns of a function's parameters.
let private parametersOf (head: SynPat) =
    match head with
    | SynPat.LongIdent (argPats = SynArgPats.Pats ps) -> ps
    | _ -> []

let private receiverOf (SynBinding (headPat = head)) =
    match head with
    | SynPat.LongIdent (longDotId = SynLongIdent (id = [ receiver; _ ])) when receiver.idText <> "_" -> Some receiver.idText
    | _ -> None

/// The query a query { } holds.
let private (|Query|_|) (o: obj) =
    match o with
    | :? SynExpr as e ->
        match e with
        | SynExpr.App (funcExpr = SynExpr.Ident builder; argExpr = SynExpr.ComputationExpr (expr = body)) when builder.idText = "query" -> Some body
        | _ -> None
    | _ -> None

/// What stands before a query's into, and the name after it.
let private (|Into|_|) e =
    match e with
    | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (funcExpr = before; argExpr = SynExpr.Ident into); argExpr = grouped) when into.idText = "into" -> Some (before, grouped)
    | _ -> None

/// The names a query's join, groupJoin and into declare, which read as
/// arguments: each with where the query sees it. A join's own name is seen in
/// the right key of its condition and, unless an into follows, after it.
let private queryNames (query: SynExpr) =
    let rec names e =
        match e with
        | SynExpr.Ident i -> [ i.idText ]
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner) -> names inner
        | SynExpr.Tuple (exprs = es) -> List.collect names es
        | _ -> []
    let after (r: range) = Range.mkRange r.FileName r.End query.Range.End
    let rec rightKey e =
        match e with
        | SynExpr.Paren (expr = inner) -> rightKey inner
        | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (isInfix = true); argExpr = right) -> right.Range
        | _ -> e.Range
    [ for o in everything (function Query _ -> false | _ -> true) query do
          match o with
          | :? SynExpr as e ->
              match e with
              | SynExpr.JoinIn (lhsExpr = SynExpr.App (argExpr = joined); rhsExpr = Into (SynExpr.App (argExpr = condition), _)) ->
                  for name in names joined do name, [ joined.Range; rightKey condition ]
              | SynExpr.JoinIn (lhsExpr = SynExpr.App (argExpr = joined); rhsExpr = SynExpr.App (argExpr = condition)) ->
                  for name in names joined do name, [ joined.Range; rightKey condition; after condition.Range ]
              | Into (_, grouped) ->
                  for name in names grouped do name, [ grouped.Range; after grouped.Range ]
              | _ -> ()
          | _ -> () ]

let rec private isFunctionType (t: SynType) =
    match t with
    | SynType.Paren (innerType = t)
    | SynType.WithGlobalConstraints (typeName = t) -> isFunctionType t
    | t -> t.IsFun

let private dataTypes =
    set [ "bool"; "byte"; "sbyte"; "int8"; "uint8"; "int16"; "uint16"; "int"; "int32"; "uint"; "uint32"; "int64"; "uint64"; "nativeint"; "unativeint"
          "float"; "double"; "float32"; "single"; "decimal"; "bigint"; "char"; "string"; "unit" ]

let private collectionTypes = set [ "list"; "List"; "array"; "seq"; "option"; "voption"; "Set"; "Map"; "ResizeArray"; "Dictionary"; "HashSet" ]

/// Is t the type of data that holds no function, whatever other files declare?
/// Any name but these may abbreviate a function's type.
let rec private isDataType (t: SynType) =
    LargeStack.guard ()
    let isOne (names: Set<string>) t =
        match t with
        | SynType.LongIdent (SynLongIdent (id = ids)) when not ids.IsEmpty -> names.Contains (List.last ids).idText
        | _ -> false
    match t with
    | SynType.Paren (innerType = t)
    | SynType.Array (elementType = t) -> isDataType t
    | SynType.App (typeName = name; typeArgs = args) -> isOne collectionTypes name && List.forall isDataType args
    | t -> isOne dataTypes t

/// The names a pattern gives a type itself, and whether a type around each is such.
let private typedNames (isSuch: SynType -> bool) (p: SynPat) =
    let found = ResizeArray<string * bool> ()
    // each with whether a type around it is such, if one is around it
    let pending = Collections.Generic.Stack<struct (obj * bool option)> [ struct (box p, None) ]
    while pending.Count > 0 do
        let struct (o, around) = pending.Pop ()
        match o with
        | :? SynPat as p when p.IsTyped ->
            match p with
            | SynPat.Typed (pat = named; targetType = t) -> pending.Push (struct (box named, Some (around = Some true || isSuch t)))
            | _ -> ()
        | _ ->
            match around, nameBound true o with
            | Some such, Some name -> found.Add (name, such)
            | _ -> ()
            for x in fieldsOf o do pending.Push (struct (x, around))
    found

let private functionBinding (b: SynBinding) =
    hasArgs b ||
    match bindingExpr b with
    | SynExpr.Typed (targetType = t) -> isFunctionType t
    | _ -> false

let private bindersIn (tree: ParsedInput) : Binders =
    let found = ResizeArray<string * (range * Bound)> ()
    let add bound (ranges: range list) (name: string) = for r in ranges do found.Add (name, (r, bound))
    let addPattern mustMatch ranges p =
        patternNames mustMatch p |> Seq.iter (add Another ranges)
        // For equal ranges Spans selects the later entry.
        for name, isFunction in typedNames isFunctionType p do
            if isFunction then add LocalFunction ranges name
    let receivers bound (bs: SynBinding seq) =
        for SynBinding (headPat = head) as b in bs do receiverOf b |> Option.iter (add bound [ head.Range; (bindingExpr b).Range ])
    let rec memberBindings (ms: SynMemberDefn list) =
        ms
        |> List.collect (function
            | SynMemberDefn.Member (b, _) -> [ b ]
            | SynMemberDefn.GetSetMember (get, set, _, _) -> Option.toList get @ Option.toList set
            | SynMemberDefn.Interface (members = Some inner) -> memberBindings inner
            | _ -> [])
    let typeMembers (r: range) (ms: SynMemberDefn list) =
        for m in ms do
            match m with
            | SynMemberDefn.ImplicitCtor (selfIdentifier = Some self) -> add Instance [ r ] self.idText
            | _ -> ()
        receivers Instance (memberBindings ms)
    for o in everything (fun _ -> true) tree do
        match o with
        | :? SynTypeDefn as t ->
            let (SynTypeDefn (typeRepr = repr; members = ms; implicitConstructor = ctor)) = t
            match repr with
            | SynTypeDefnRepr.ObjectModel (members = inner) -> typeMembers t.Range inner
            | _ -> ()
            typeMembers t.Range (Option.toList ctor @ ms)
        | :? SynBinding as b ->
            match b with
            | SynBinding (headPat = SynPat.LongIdent (argPats = args) as head; expr = e) ->
                match args with
                | SynArgPats.Pats ps -> ps |> List.iter (addPattern true [ head.Range; e.Range ])
                | args -> boundNames args |> Set.iter (add Another [ head.Range; e.Range ])
            | _ -> ()
        | :? SynMatchClause as c ->
            let (SynMatchClause (pat = p)) = c
            addPattern false [ c.Range ] p
        | :? SynExpr as e ->
            match e with
            | SynExpr.LetOrUse { IsRecursive = isRec; Bindings = bs; Body = body } ->
                for SynBinding (headPat = head) as b in bs do
                    // one range for a recursive name: one for each binding would be quadratic
                    let ranges = if isRec then [ e.Range ] else [ head.Range; body.Range ]
                    match head with
                    | SynPat.LongIdent (longDotId = SynLongIdent (id = [ name ]); argPats = SynArgPats.Pats args) when args.IsEmpty || Char.IsLower name.idText[0] || hasArgs b ->
                        add (if functionBinding b then LocalFunction else Another) ranges name.idText
                    | _ when functionBinding b -> patternNames true head |> Seq.iter (add LocalFunction ranges)
                    | _ -> addPattern true ranges head
            | SynExpr.Lambda (parsedData = Some (ps, _)) -> ps |> List.iter (addPattern true [ e.Range ])
            | SynExpr.For (ident = i; doBody = body) -> add Another [ i.idRange; body.Range ] i.idText
            | SynExpr.ForEach (pat = p; bodyExpr = body) -> addPattern true [ p.Range; body.Range ] p
            | Query body -> for name, seen in queryNames body do add Another seen name
            | SynExpr.ObjExpr (bindings = bs; members = ms; extraImpls = impls) ->
                receivers Another bs
                receivers Another (memberBindings ms)
                for SynInterfaceImpl (bindings = bs; members = ms) in impls do
                    receivers Another bs
                    receivers Another (memberBindings ms)
            | _ -> ()
        | _ -> ()
    let binders = Binders ()
    for name, spans in found |> Seq.groupBy fst do binders[name] <- Spans (Seq.map snd spans)
    binders

/// What name stands for at a place; None where only a field or something
/// outside the file declares it.
let private boundAt (binders: Binders) name position = Dictionary.tryGetValue name binders >>= fun spans -> spans.At position

/// What a name the file declares outside any body may stand for.
[<Flags>]
type private Meaning =
    | Unknown = 0uy
    /// A module or class value, or a constructor's parameter, that holds no function.
    | Data = 1uy
    /// A value that may hold a function.
    | Unsure = 2uy
    /// A function or operator bound with arguments, in a body too.
    | Function = 4uy
    /// A union's or an exception's, or an active pattern's of what it matches alone.
    | Case = 8uy
    /// A type that code of its own makes.
    | Class = 16uy
    /// An active pattern given more than what it matches.
    | ActivePattern = 32uy

/// What the file's declarations say of names used outside any local's scope.
type private Known =
    { /// Its namespaces, modules, abbreviations and types with members: what a
      /// path through one reaches may be named without it too, once opened.
      Owners: Set<string>
      Meanings: Collections.Generic.IReadOnlyDictionary<string, Meaning> }

    member k.Meaning name = IReadOnlyDictionary.tryGetValue name k.Meanings |> Option.defaultValue Meaning.Unknown

    /// Does name stand for something that is no function, nor holds one?
    member k.HoldsNoFunction name =
        let m = k.Meaning name
        hasAny (Meaning.Data ||| Meaning.Case) m && not (hasAny (Meaning.Unsure ||| Meaning.Function) m)

    /// Is name a case's alone?
    member k.IsCase name = k.Meaning name = Meaning.Case

/// Can what e gives be told to be no function?
let rec private isPlainValue (e: SynExpr) =
    LargeStack.guard ()
    match e with
    | SynExpr.Paren (expr = e)
    | SynExpr.Typed (expr = e) -> isPlainValue e
    | SynExpr.Const _
    | SynExpr.InterpolatedString _
    | SynExpr.ObjExpr _
    | SynExpr.Null _ -> true
    | SynExpr.Record _
    | SynExpr.AnonRecd _
    | SynExpr.ArrayOrList _
    | SynExpr.ArrayOrListComputed _
    | SynExpr.Sequential _
    | SynExpr.Tuple _
    | SynExpr.New _ -> childExprs e |> Seq.forall isPlainValue
    // a construction, as Dictionary<_, _> () is
    | SynExpr.App (isInfix = false; funcExpr = f; argExpr = (SynExpr.Paren _ | SynExpr.Const _ as arg)) -> isTypeName f && isPlainValue arg
    | _ -> false

and private isTypeName (f: SynExpr) =
    match f with
    | SynExpr.TypeApp (expr = f) -> isTypeName f
    | SynExpr.Ident i -> Char.IsUpper i.idText[0]
    | _ -> false

let private knownIn (tree: ParsedInput) : Known =
    let owners, meanings = Collections.Generic.HashSet<string> (), Collections.Generic.Dictionary<string, Meaning> ()
    let add (meaning: Meaning) (name: string) =
        meanings[name] <- Dictionary.tryGetValue name meanings |> option ((|||) meaning) meaning
    /// (|Even|_|) n defines Even, which binds what it is given like a case, but (|DivBy|_|) d n's DivBy is given d.
    let addPattern (SynBinding (headPat = head; expr = e)) =
        let takesOne =
            match head, stripTyped e with
            | SynPat.LongIdent (argPats = SynArgPats.Pats [ _ ]), (SynExpr.Lambda _ | SynExpr.MatchLambda _) -> false
            | SynPat.LongIdent (argPats = SynArgPats.Pats [ _ ]), _ -> true
            | _, SynExpr.MatchLambda _ -> (match head with SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _)) -> false | _ -> true)
            | _ -> false
        match headName head with
        | Some name when name.StartsWith "|" ->
            name.Split '|' |> Seq.filter (fun case -> case <> "" && case <> "_") |> Seq.iter (add (if takesOne then Meaning.Case else Meaning.ActivePattern))
        | _ -> ()
    let names (ids: Ident list) = for i in ids do owners.Add i.idText |> ignore
    let bound (SynBinding (headPat = head; expr = e) as b) =
        addPattern b
        if functionBinding b then headName head |> Option.iter (add Meaning.Function)
        else patternNames true head |> Seq.iter (add (if isPlainValue e then Meaning.Data else Meaning.Unsure))
    for o in everything (fun _ -> true) tree do
        match o with
        | :? SynModuleOrNamespace as m -> let (SynModuleOrNamespace (longId = ids)) = m in names ids
        | :? SynModuleDecl as d ->
            match d with
            | SynModuleDecl.ModuleAbbrev (ident = i) -> names [ i ]
            | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (longId = ids)) -> names ids
            | SynModuleDecl.Let (bindings = bs) -> List.iter bound bs
            | _ -> ()
        | :? SynTypeDefn as t ->
            let (SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr; members = ms; implicitConstructor = ctor)) = t
            match repr with
            | SynTypeDefnRepr.ObjectModel _ -> add Meaning.Class (List.last ids).idText
            | _ -> ()
            match repr with
            | SynTypeDefnRepr.Simple (simpleRepr = (SynTypeDefnSimpleRepr.Record _ | SynTypeDefnSimpleRepr.Union _ | SynTypeDefnSimpleRepr.Enum _)) when ms.IsEmpty && ctor.IsNone -> ()
            | _ -> names ids
        | :? SynMemberDefn as m ->
            match m with
            | SynMemberDefn.LetBindings (bindings = bs) -> List.iter bound bs
            | SynMemberDefn.ImplicitCtor (ctorArgs = args) -> typedNames isFunctionType args |> Seq.iter (fun (name, isFunction) -> add (if isFunction then Meaning.Unsure else Meaning.Data) name)
            | _ -> ()
        | :? SynUnionCase as c -> add Meaning.Case (caseName c)
        | :? SynExpr as e ->
            match e with
            | SynExpr.LetOrUse { Bindings = bs } -> for b in bs do if hasArgs b then addPattern b
            | _ -> ()
        | _ -> ()
    { Owners = Set.ofSeq owners; Meanings = meanings }

type private Context =
    { Path: string
      /// The code tokens in order, by line.
      Code: Token array
      Lines: string array
      /// Where each line starts in the source as read, carriage returns and all.
      LineStarts: int array
      /// The namespace declarations are in: a module's own name is a type's.
      Namespace: string
      /// The attributes that make a function a test.
      Marks: Set<string>
      /// The modules and types around a declaration as runners name them,
      /// outermost first, generic types with their arity.
      Types: string list
      /// Where record labels and named arguments start.
      Labels: Set<SourcePosition>
      /// What the file's names that are not values say.
      NameUses: NameUses
      /// What hides a name, and where.
      Binders: Binders
      /// What its declarations say of the names no local has.
      Known: Known
      /// Where types are written.
      TypeSpans: Spans<unit>
      Fields: FieldScope
      /// The fields of the types read so far, by owner: an extension follows its type.
      FieldsOf: Collections.Generic.Dictionary<string, FieldScope>
      /// The attributes on those modules and types.
      TypeAttributes: AttributeUse list
      /// The framework [<Tests>] values hold tests of, if the file opens one.
      ValueTests: ValueTests option
      /// Whether names the file's modules and classes declare make tests: those
      /// that do, and those that hide one that does.
      TestNames: Map<string, bool> }

/// Where the tokens of a body name fields of the type around it, its instance,
/// or something outside the scope of a local of that name.
let private fieldRoles (ctx: Context) (tokens: Token list) : FieldRoles =
    let roles = FieldRoles ()
    let ts = Array.ofList tokens
    let nameOf (t: Token) = if t.Text.Length > 4 && t.Text.StartsWith "``" then t.Text[2 .. t.Text.Length - 3] else t.Text
    let follows i qualifier = i > 0 && ts[i - 1].Text = qualifier
    let qualified i = follows i "." || follows i "?."
    let mark i role = roles[ts[i].Position] <- role
    for i in 0 .. ts.Length - 1 do
        let t = ts[i]
        if t.Kind = Identifier && not (ctx.Labels.Contains t.Position) then
            let name = nameOf t
            if not (qualified i) then
                match boundAt ctx.Binders name t.Position with
                | Some (Another | LocalFunction) -> ()
                | Some Instance -> mark i BodyRole.Self
                | None ->
                    if ctx.Fields.Bare.Contains name && (ctx.TypeSpans.At t.Position).IsNone then mark i BodyRole.Field
                    elif ctx.Binders.ContainsKey name then mark i BodyRole.Other
            elif i >= 2 && follows i "." && ctx.Fields.Qualified.Contains name && ts[i - 2].Kind = Identifier && not (qualified (i - 2))
                 && boundAt ctx.Binders (nameOf ts[i - 2]) ts[i - 2].Position = Some Instance then
                mark i BodyRole.Field
                mark (i - 2) BodyRole.SelfQualifier
    roles

// --- tests ----------------------------------------------------------------

let private rangeText (lines: string array) (r: range) =
    let line n = if n >= 1 && n <= lines.Length then lines[n - 1] else ""
    let cut (text: string) start stop = text.Substring (min start text.Length, max 0 (min stop text.Length - min start text.Length))
    if r.StartLine = r.EndLine then cut (line r.StartLine) r.StartColumn r.EndColumn
    else
        [ yield cut (line r.StartLine) r.StartColumn Int32.MaxValue
          for n in r.StartLine + 1 .. r.EndLine - 1 do
              yield line n
          yield cut (line r.EndLine) 0 r.EndColumn ]
        |> String.concat "\n"

let private dotted (ids: Ident list) = ids |> List.map _.idText |> String.concat "."

/// The function an application calls, when an identifier names it: its text and last name.
let rec private callee (text: range -> string) (f: SynExpr) =
    match f with
    | SynExpr.Ident i -> Some (i.idText, i.idText)
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some (dotted ids, (List.last ids).idText)
    | SynExpr.DotGet (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some (collapse (text f.Range), (List.last ids).idText)
    | SynExpr.TypeApp (expr = inner) -> callee text inner
    | _ -> None

/// A curried application's function and the arguments it is applied to.
let rec private curried (e: SynExpr) =
    match e with
    | SynExpr.App (_, false, f, a, _) when (match f with SynExpr.App (isInfix = true) -> false | _ -> true) ->
        let h, args = curried f
        h, args @ [ a ]
    | _ -> e, []

/// The functions an application chain calls, each with its arguments,
/// operators' operands and method chains included, a pipe's function applied
/// to what it pipes last, and the expressions outside it: arguments, and
/// operands that aren't applications.
let rec private spine (e: SynExpr) : (SynExpr * SynExpr list) list * SynExpr list =
    let piped (f: SynExpr) (a: SynExpr) spread =
        let h, args = curried f
        let hc, ho = spine h
        let ac, ao = spine a
        let items =
            match a with
            | SynExpr.Paren (expr = SynExpr.Tuple (isStruct = false; exprs = xs)) when spread -> xs
            | _ -> [ a ]
        ac @ (h, args @ items) :: hc, ao @ ho @ args
    LargeStack.guard ()
    match e with
    | Infix ("op_PipeRight" | "op_PipeRight2" | "op_PipeRight3" as op, left, right) -> piped right left (op <> "op_PipeRight")
    | Infix ("op_PipeLeft" | "op_PipeLeft2" | "op_PipeLeft3" as op, left, right) -> piped left right (op <> "op_PipeLeft")
    | SynExpr.App (_, false, SynExpr.App (_, true, _, left, _), right, _) ->
        let lc, lo = spine left
        let rc, ro = spine right
        lc @ rc, lo @ ro
    | SynExpr.App (isInfix = false) ->
        let f, args = curried e
        let fc, fo = spine f
        (f, args) :: fc, fo @ args
    | SynExpr.App (funcExpr = f; argExpr = a) ->
        let fc, fo = spine f
        (f, [ a ]) :: fc, fo @ [ a ]
    | SynExpr.DotGet (expr = inner)
    | SynExpr.TypeApp (expr = inner) -> spine inner
    | _ -> [], [ e ]

let rec private isLiteral (e: SynExpr) =
    match e with
    | SynExpr.Const (SynConst.Unit, _) -> false
    | SynExpr.Const _
    | SynExpr.Null _ -> true
    | SynExpr.Paren (expr = inner) -> isLiteral inner
    | SynExpr.App (_, false, SynExpr.Ident op, SynExpr.Const _, _) -> op.idText = "op_UnaryNegation"
    | _ -> false

/// The arguments as written: a parenthesized tuple's items, each without parentheses.
let private arguments (text: range -> string) (args: SynExpr list) =
    let rec bare =
        function
        | SynExpr.Paren (expr = inner) -> bare inner
        | e -> e
    match args with
    | [ SynExpr.Paren (expr = SynExpr.Tuple (isStruct = false; exprs = items)) ] -> items
    | _ -> args |> List.map bare
    |> List.map (fun a -> { Text = collapse (text a.Range); Literal = isLiteral a })

/// Every call under e, with the application chain it is part of: all of
/// x |> should equal 1 for should, and do! or let! before what they await.
let rec private invocations (text: range -> string) (e: SynExpr) : Invocation list =
    let rec within (outer: range option) (e: SynExpr) =
        match e with
        | SynExpr.App _ ->
            let calls, others = spine e
            // what an assertion's result is piped into to drop it isn't part of it
            let r =
                match outer, e with
                | Some o, _ -> o
                | _, SynExpr.App (_, false, SynExpr.App (_, true, op, left, _), SynExpr.Ident i, _) when opName op = Some "op_PipeRight" && i.idText = "ignore" -> left.Range
                | _ -> e.Range
            [ for f, args in calls do
                  match callee text f with
                  | Some (c, n) ->
                      yield
                          { Callee = c
                            Name = n
                            Arguments = arguments text args
                            Chain = collapse (text r)
                            Span = sourceSpan r }
                  | None -> () ]
            @ (others |> List.collect (invocations text))
        | SynExpr.Paren (expr = inner) when outer.IsSome -> within outer inner
        | SynExpr.DoBang (expr = awaited; range = r)
        | SynExpr.YieldOrReturnFrom (expr = awaited; range = r) -> within (Some r) awaited
        | SynExpr.LetOrUse ({ Bindings = b :: ands; Body = body } as l) when l.IsBang ->
            let awaited = bindingExpr b
            within (Some (Range.unionRanges l.Range.StartRange awaited.Range)) awaited
            @ (ands |> List.collect (bindingExpr >> invocations text))
            @ invocations text body
        | _ -> children e |> List.collect (invocations text)
    within None e

/// The names an expression refers to, its helpers' bodies left out.
let private names =
    gather (fun e ->
        match e with
        | SynExpr.Ident i -> [ i.idText ]
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ i ])) -> [ i.idText ]
        | _ -> [])

/// A test's calls: its own and those of the helpers it refers to, in its
/// body or among the enclosing ones given.
let private testInvocations (text: range -> string) (enclosing: SynBinding list) (body: SynExpr) =
    let rec reach (bodies: SynExpr list) =
        let named = bodies |> List.collect names |> Set.ofList
        let more =
            (bodies |> List.collect helpersIn) @ enclosing
            |> List.filter (fun (SynBinding (headPat = head)) -> headName head |> Option.exists named.Contains)
            |> List.map bindingExpr
            |> List.filter (fun h -> bodies |> List.forall (fun b -> b.Range <> h.Range))
        if more.IsEmpty then bodies else reach (bodies @ more)
    reach [ body ] |> List.collect (invocations text)

let private argument (text: range -> string) name (e: SynExpr) =
    { Name = name
      Text =
        match e with
        | SynExpr.Const (SynConst.String (text = t), _) -> t
        | other -> text other.Range
      IsNull = (match e with SynExpr.Null _ -> true | _ -> false) }

/// An attribute's arguments; Name = value sets a property.
let rec private attributeArgs (text: range -> string) (e: SynExpr) =
    match e with
    | SynExpr.Paren (expr = inner) -> attributeArgs text inner
    | SynExpr.Tuple (exprs = es) -> es |> List.collect (attributeArgs text)
    | SynExpr.Const (SynConst.Unit, _) -> []
    | Infix ("op_Equality", SynExpr.Ident p, value) -> [ argument text (Some p.idText) value ]
    | other -> [ argument text None other ]

let private attributeUses text (attrs: SynAttributes) : AttributeUse list =
    attrs |> List.collect _.Attributes |> List.map (fun a -> attributeName (dotted a.TypeName.LongIdent), attributeArgs text a.ArgExpr)

let private isUnit =
    function
    | SynExpr.Const (SynConst.Unit, _) -> true
    | _ -> false

/// Namespace, the modules and types around it joined by +, and name, as test runners report a test.
let private testId (ctx: Context) name = runnerName [ ctx.Namespace ] ctx.Types name

/// The code tokens in r, the named helpers in it and their `let` and modifiers left out.
let private ownTokens (ctx: Context) (r: range) (helperRanges: range list) =
    // A binding's range starts at its name, so a helper's `let` and modifiers sit just before it.
    let leadsHelper (t: Token) =
        t.Kind = Keyword && bindingLead.Contains t.Text
        && helperRanges |> List.exists (fun h -> t.Line = h.StartLine && t.Column - 1 < h.StartColumn)
    tokensIn ctx.Code r (fun t -> not (leadsHelper t) && helperRanges |> List.forall (fun h -> not (inRange h t)))

// --- terms ----------------------------------------------------------------
//
// A body becomes a term by reflection too: each syntax value is a node
// labelled by its case, the names, constants and types it holds are words of
// its label, and lists, options and tuples stand open in their parent.

/// A union value's case: its name, its fields' names and a reader for them.
type private CaseInfo = { Case: string; Names: string array; Read: obj -> obj array }

let private caseReaders = ConcurrentDictionary<Type, obj -> CaseInfo> ()

/// A let or use, whose one field is a record, by what that record holds.
let private letOrUse =
    { Case = nameof SynExpr.LetOrUse
      Names = [| "isRecursive"; "isUse"; "isFromSource"; "isBang"; "bindings"; "body" |]
      Read =
        function
        | :? SynExpr as e ->
            match e with
            | SynExpr.LetOrUse l -> [| l.IsRecursive; l.IsUse; l.IsFromSource; l.IsBang; l.Bindings; l.Body |]
            | _ -> [||]
        | _ -> [||] }

let private caseOf (o: obj) =
    let read =
        caseReaders.GetOrAdd (o.GetType (), Func<Type, obj -> CaseInfo> (fun t ->
            if FSharpType.IsUnion (t, true) then
                let tag = FSharpValue.PreComputeUnionTagReader (t, true)
                let cases =
                    FSharpType.GetUnionCases (t, true)
                    |> Array.map (fun c ->
                        if c.Name = letOrUse.Case then letOrUse
                        else
                            { Case = c.Name
                              Names = c.GetFields () |> Array.map _.Name
                              Read = FSharpValue.PreComputeUnionReader (c, true) })
                fun o -> cases[tag o]
            elif FSharpType.IsRecord (t, true) then
                let info = { Case = t.Name; Names = FSharpType.GetRecordFields (t, true) |> Array.map _.Name; Read = FSharpValue.PreComputeRecordReader (t, true) }
                fun _ -> info
            else
                let info = { Case = t.Name; Names = [||]; Read = fun _ -> [||] }
                fun _ -> info))
    read o

/// Syntax that says nothing about what code does: where it is, its doc
/// comments, its debug points and what the compiler infers about arguments.
let private unsaid =
    [ typeof<SynValData>; typeof<SynValInfo>; typeof<SynArgInfo>; typeof<FSharp.Compiler.Xml.PreXmlDoc>; typeof<SynAttributeList>; typeof<SynAttribute>; typeof<SynAccess> ]
    |> List.map _.Name
    |> set

let private triviaNamespace = typeof<FSharp.Compiler.SyntaxTrivia.SynExprLambdaTrivia>.Namespace

/// What the names of debug point types, such as DebugPointAtBinding, start with.
let private debugPoint = "DebugPoint"

let private silent (t: Type) =
    t = typeof<range> || t.Namespace = triviaNamespace || unsaid.Contains t.Name
    || (not (isNull t.DeclaringType) && unsaid.Contains t.DeclaringType.Name)
    || t.Name.StartsWith debugPoint || (not (isNull t.DeclaringType) && t.DeclaringType.Name.StartsWith debugPoint)

let private isSyntax (t: Type) = t.Namespace = syntaxNamespace && not (silent t)

/// Fields where a parameter can't stand in for the expression: what is
/// called, and what is assigned to.
let private nameOnly =
    set [ nameof SynExpr.App, "funcExpr"
          nameof SynExpr.TypeApp, "expr"
          nameof SynExpr.Set, "targetExpr"
          nameof SynExpr.DotIndexedSet, "objectExpr"
          nameof SynExpr.NamedIndexedPropertySet, "longDotId" ]

/// What the constructs below belong to: a computation expression, or a list or array comprehension.
let private ceScopes = set [ nameof SynExpr.ComputationExpr; nameof SynExpr.ArrayOrListComputed ]

/// Constructs the names they bind end with.
let private scopes =
    set [ nameof SynExpr.Lambda; nameof SynExpr.LetOrUse; nameof SynExpr.For; nameof SynExpr.ForEach; nameof SynMatchClause ]

/// Constructs that only make sense inside their computation expression.
let private ceOnly =
    set [ nameof SynExpr.YieldOrReturn
          nameof SynExpr.YieldOrReturnFrom
          nameof SynExpr.MatchBang
          nameof SynExpr.DoBang
          nameof SynExpr.WhileBang ]

/// Is o a let! or use!, its and!s with it? The syntax tree has them as a LetOrUse.
let private isBang (o: obj) =
    match o with
    | :? SynExpr as e ->
        match e with
        | SynExpr.LetOrUse l -> l.IsBang
        | _ -> false
    | _ -> false

let private pipeRight = PrettyNaming.CompileOpName "|>"

let private isPipe (op: SynExpr) =
    match op with
    | SynExpr.Ident i
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ i ])) -> i.idText = pipeRight
    | _ -> false

let private operatorName (op: SynExpr) =
    match op with
    | SynExpr.Ident i -> i.idText
    | SynExpr.LongIdent (longDotId = l) -> l.LongIdent |> List.map _.idText |> String.concat "."
    | _ -> ""

/// A constant's label: its case and value, a decimal's, a numeric literal's
/// and a unit of measure's included.
let rec private constText (text: range -> string) (c: SynConst) =
    match c with
    | SynConst.String (text = s) -> "\"" + s + "\""
    | SynConst.Char c -> $"'{c}'"
    | SynConst.Unit -> "()"
    | SynConst.Measure (constant = c; synMeasure = m) -> constText text c + "<" + text m.Range + ">"
    | c ->
        let part (f: obj) =
            match f with
            | null -> None
            | :? string as s -> Some s
            | :? decimal as d -> Some (d.ToString Globalization.CultureInfo.InvariantCulture)
            | :? (byte array) as bytes -> Some (Convert.ToHexString bytes)
            | f when f.GetType().IsPrimitive -> Some (string f)
            | _ -> None
        let info = caseOf c
        info.Case + " " + (info.Read c |> Array.choose part |> String.concat " ")

/// Is e a let of one value, which code after it can move with? A use ends
/// where its scope does.
let private movableLet (e: SynExpr) =
    match e with
    | SynExpr.LetOrUse ({ Bindings = [ _ ] } as l) -> not l.IsBang && not l.IsUse
    | _ -> false

let private words = Text.RegularExpressions.Regex (@"[\w']+", Text.RegularExpressions.RegexOptions.Compiled)
let private quotedNames = Text.RegularExpressions.Regex (@"``([^`\r\n]+)``", Text.RegularExpressions.RegexOptions.Compiled)

/// Every name in the text of r with its line and column, both from 1, and some words that are none.
let private namesWithin (lines: string array) (r: range) =
    seq {
        for n in max 1 r.StartLine .. min lines.Length r.EndLine do
            let text = lines[n - 1]
            let first = if n = r.StartLine then r.StartColumn else 0
            let stop = if n = r.EndLine then r.EndColumn else text.Length
            // the part of r alone: many ranges can share one long line
            let part = text.Substring (min first text.Length, max 0 (min stop text.Length - first))
            let at index = { SourcePosition.Line = n; SourcePosition.Column = first + index + 1 }
            for m in words.Matches part do struct (m.Value, at m.Index)
            for m in quotedNames.Matches part do struct (m.Groups[1].Value, at m.Index)
    }


let private failers = set [ "failwith"; "failwithf"; "invalidOp"; "invalidArg"; "nullArg" ]

// --- effects --------------------------------------------------------------
//
// What an expression's own code does to the places it names. The parse tree
// has no types: a function the file can't tell is pure may change what it is
// handed and the module or instance around it.

/// Functions of FSharp.Core that only hand on or make a value.
let private pureCore = set [ "not"; "isNull"; "fst"; "snd"; "id"; "ignore"; "box"; "ref" ]

/// The operators of FSharp.Core that run no function they are handed.
let private plainOperators =
    [ "+"; "-"; "*"; "/"; "%"; "**"; "="; "<>"; "<"; ">"; "<="; ">="; "&&"; "||"; "&"; "or"; "@"; "^"; "::"; ".."; ".. .."
      "&&&"; "|||"; "^^^"; "<<<"; ">>>"; "~-"; "~+"; "~~~"; "!" ]
    |> List.map PrettyNaming.CompileOpName
    |> set

let private assignsRef = PrettyNaming.CompileOpName ":="

let private delegateCalls = set [ "Invoke"; "DynamicInvoke"; "BeginInvoke" ]

/// What each kind of expression's own code does, of those Effector.Enter
/// doesn't read closer; any other runs code the tool can't see.
let private conducts =
    let plain =
        [ nameof SynExpr.Const; nameof SynExpr.Typed; nameof SynExpr.Tuple; nameof SynExpr.AnonRecd; nameof SynExpr.ArrayOrList
          nameof SynExpr.Record; nameof SynExpr.For; nameof SynExpr.IndexRange; nameof SynExpr.IndexFromEnd; nameof SynExpr.Do
          nameof SynExpr.TypeApp; nameof SynExpr.TryWith; nameof SynExpr.TryFinally; nameof SynExpr.SequentialOrImplicitYield
          nameof SynExpr.Typar; nameof SynExpr.TypeTest; nameof SynExpr.Upcast; nameof SynExpr.InferredUpcast; nameof SynExpr.Null
          nameof SynExpr.ImplicitZero; nameof SynExpr.Fixed; nameof SynExpr.DebugPoint ]
    let assumed =
        [ Getter, [ nameof SynExpr.DotIndexedGet ]
          Conversion, [ nameof SynExpr.Downcast; nameof SynExpr.InferredDowncast; nameof SynExpr.InterpolatedString ] ]
    readOnlyDict
        [ for case in plain -> case, Plain
          for a, cases in assumed do
              for case in cases -> case, Assumed a ]

/// What runs unseen code that its body or clauses are no operand of, by kind and field.
let private outOfReach =
    set [ nameof SynExpr.ForEach, "bodyExpr"; nameof SynExpr.MatchBang, "clauses"; nameof SynExpr.WhileBang, "doExpr" ]

/// Scopes whose names their last part alone can use.
let private seenLast (e: SynExpr) =
    match e with
    | SynExpr.LetOrUse l -> not l.IsRecursive
    | SynExpr.For _
    | SynExpr.ForEach _ -> true
    | _ -> false

/// Does p match whatever it is given? Any case may not be the only one of its union.
let rec private alwaysMatches (p: SynPat) =
    LargeStack.guard ()
    match p with
    | SynPat.Wild _
    | SynPat.Named _
    | SynPat.OptionalVal _
    | SynPat.Const (constant = SynConst.Unit) -> true
    | SynPat.Paren (pat = p)
    | SynPat.Typed (pat = p)
    | SynPat.Attrib (pat = p) -> alwaysMatches p
    | SynPat.As (lhsPat = l; rhsPat = r) -> alwaysMatches l && alwaysMatches r
    | SynPat.Tuple (elementPats = ps) -> List.forall alwaysMatches ps
    | SynPat.LongIdent (longDotId = SynLongIdent (id = [ i ]); argPats = SynArgPats.Pats []) -> Char.IsLower i.idText[0]
    | _ -> false

/// The cases that together are all of a type every file sees.
let private wholeTypes = [ set [ "true"; "false" ]; set [ "Some"; "None" ]; set [ "ValueSome"; "ValueNone" ]; set [ "Ok"; "Error" ]; set [ "[]"; "::" ] ]

/// The name a handler's pattern gives the caught exception: ex, :? E as ex.
let rec private caughtName =
    function
    | SynPat.Named (ident = SynIdent (id, _))
    | SynPat.As (rhsPat = SynPat.Named (ident = SynIdent (id, _))) -> Some id.idText
    | SynPat.Paren (p, _)
    | SynPat.Typed (p, _, _) -> caughtName p
    | _ -> None

/// Do clauses take every value, as far as can be told without types? A case
/// that isShared is one every file sees, and not one the file declares.
let private coverAll (isShared: string -> bool) (clauses: SynMatchClause list) =
    let taken = Collections.Generic.HashSet<string> ()
    let pending = Collections.Generic.Stack<SynPat> ()
    for SynMatchClause (pat = p) as c in clauses do
        if not (clauseGuarded c) then pending.Push p
    while pending.Count > 0 do
        match pending.Pop () with
        | SynPat.Paren (pat = p) -> pending.Push p
        | SynPat.Or (lhsPat = l; rhsPat = r) ->
            pending.Push l
            pending.Push r
        | SynPat.Const (constant = SynConst.Bool b) -> taken.Add (if b then "true" else "false") |> ignore
        | SynPat.ArrayOrList (isArray = false; elementPats = []) -> taken.Add "[]" |> ignore
        | SynPat.ListCons (lhsPat = l; rhsPat = r) when alwaysMatches l && alwaysMatches r -> taken.Add "::" |> ignore
        | SynPat.LongIdent (longDotId = SynLongIdent (id = ids); argPats = SynArgPats.Pats ps) when List.forall alwaysMatches ps -> taken.Add (List.last ids).idText |> ignore
        | p when alwaysMatches p -> taken.Add "_" |> ignore
        | _ -> ()
    taken.Contains "_" || wholeTypes |> List.exists (Set.forall (fun case -> taken.Contains case && isShared case))

/// An expression with what only groups it or gives it a type left out.
let rec private bare (e: SynExpr) =
    match e with
    | SynExpr.Paren (expr = e)
    | SynExpr.Typed (expr = e)
    | SynExpr.TypeApp (expr = e) -> bare e
    | e -> e

let rec private withoutParens (e: SynExpr) =
    match e with
    | SynExpr.Paren (expr = e) -> withoutParens e
    | e -> e

/// xs[i], which reads as an application.
let private (|Indexing|_|) (e: SynExpr) =
    match e with
    | SynExpr.App (flag = ExprAtomicFlag.Atomic; isInfix = false; funcExpr = f; argExpr = (SynExpr.ArrayOrListComputed _ | SynExpr.ArrayOrList _ as index)) -> Some (f, index)
    | _ -> None

let private (|Path|_|) (e: SynExpr) =
    match e with
    | SynExpr.Ident i -> Some [ i ]
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some ids
    // a generic type's static member, as Cache<int>.Hits
    | SynExpr.DotGet (expr = SynExpr.TypeApp (expr = (SynExpr.Ident _ | SynExpr.LongIdent _ as t)); longDotId = SynLongIdent (id = ids)) ->
        match t with
        | SynExpr.Ident i -> Some (i :: ids)
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = path)) when not path.IsEmpty -> Some (path @ ids)
        | _ -> None
    | _ -> None

/// The path an expression reaches what it stands for from, and whether it goes
/// further: o.Lines for o.Lines[0].Total. None where code gives its start.
let rec private startOf (e: SynExpr) : (SynExpr * Ident list * bool) option =
    LargeStack.guard ()
    let further e = startOf e |> Option.map (fun (at, ids, _) -> at, ids, true)
    match e with
    | Path ids -> Some (e, ids, false)
    | SynExpr.Paren (expr = e)
    | SynExpr.Typed (expr = e)
    | SynExpr.TypeApp (expr = e)
    | SynExpr.Upcast (expr = e)
    | SynExpr.Downcast (expr = e)
    | SynExpr.InferredUpcast (expr = e)
    | SynExpr.InferredDowncast (expr = e) -> startOf e
    | SynExpr.DotGet (expr = e)
    | SynExpr.DotIndexedGet (objectExpr = e)
    | Indexing (e, _) -> further e
    | _ -> None

/// The name an expression is, casts and parentheses aside.
let rec private castName (e: SynExpr) =
    match e with
    | Path [ i ] -> Some i
    | SynExpr.Paren (expr = e)
    | SynExpr.Typed (expr = e)
    | SynExpr.Upcast (expr = e)
    | SynExpr.Downcast (expr = e)
    | SynExpr.InferredUpcast (expr = e)
    | SynExpr.InferredDowncast (expr = e) -> castName e
    | _ -> None

/// What code does to what a path names.
type private Purpose =
    | Read
    | Assign
    /// It changes what the path's end holds.
    | Change

/// Tells a term being built what each expression of a body does. locals has the
/// names bound in it, and offset where a position is.
type private Effector (b: Terms.Builder, known: Known, fields: FieldScope, binders: Binders, locals: Set<string>, parameters: SynPat list, offset: pos -> int, body: SynExpr) =
    let own = parameters |> Seq.collect (patternNames true) |> Set.ofSeq
    let marked () = Collections.Generic.HashSet<obj> HashIdentity.Reference
    // expressions whose value is called or computed with, so handed to no one
    let used = marked ()
    // where an implicit yield may stand, and where the body ends with
    let yields, tails = marked (), marked ()
    // what follows a chain's statement: the rest of the chain, or what it gives
    let rests = marked ()
    // whose value goes to what runs the code around them
    let leaving = marked ()
    // what _.Name starts with, a member of what the lambda is given
    let lambdaStarts = marked ()
    let runs, awaits = marked (), marked ()
    let mark (set: Collections.Generic.HashSet<obj>) (e: SynExpr) = set.Add (withoutParens e) |> ignore
    let using (e: SynExpr) = used.Add (bare e) |> ignore
    do mark tails body
    let boundTo (i: Ident) = boundAt binders i.idText (startPosition i.idRange)
    let isBodyOwn (i: Ident) = locals.Contains i.idText || (boundTo i).IsSome
    let isCore name = fsharpCore.Value.ContainsKey name && known.Meaning name = Meaning.Unknown
    let isCase name = known.IsCase name || isCore name && (match fsharpCore.Value[name] with UnionCase _ -> true | _ -> false)
    /// Is f in f[x] a function the file knows, or a module's by its case, given
    /// a list? A value that may hold one is taken for a table.
    let isFunction (f: SynExpr) =
        match bare f with
        | Path [ i ] ->
            boundTo i = Some LocalFunction
            || (not (isBodyOwn i) && (known.Meaning i.idText = Meaning.Function || isCore i.idText))
        | Path ids -> not (isBodyOwn ids.Head) && Char.IsUpper ids.Head.idText[0] && not (known.HoldsNoFunction (List.last ids).idText)
        | _ -> false
    /// How a function of FSharp.Core's takes its arguments.
    let takingOf (f: SynExpr) =
        let find name = Dictionary.tryGetValue name coreTaking.Value
        match bare f with
        | Path [ i ] when not (isBodyOwn i) && isCore i.idText -> find i.idText
        | Path ids when ids.Length > 1 && not (isBodyOwn ids.Head) ->
            match List.rev ids with
            | name :: m :: _ when not (known.Owners.Contains m.idText) -> find (m.idText + "." + name.idText)
            | _ -> None
        | _ -> None
    /// How the function that f a b starts with takes its arguments, if it is
    /// one of FSharp.Core's, and how many f a b gives it.
    let applied (f: SynExpr) =
        let rec start given f =
            match bare f with
            | Infix _
            | Indexing _ -> None
            | SynExpr.App (isInfix = false; funcExpr = f) when given < 8 -> start (given + 1) f // none takes more
            | f -> takingOf f |> Option.map (fun taking -> taking, given)
        start 0 f
    /// Does FSharp.Core's f call what it is given next?
    let takesFunction (f: SynExpr) = applied f |> Option.exists (fun (taking, given) -> taking.Functions.Contains given)
    // parameters whose types tell that they hold no function
    let plain = lazy (parameters |> Seq.collect (typedNames (isDataType >> not)) |> Seq.filter (snd >> not) |> Seq.map fst |> Set.ofSeq)
    // the names the body calls, which hold functions, and the values that give
    // the names each binds: a let's, an assignment's, what a match or a loop takes apart
    let called, sources =
        let names, sources = Collections.Generic.HashSet<string> (), ResizeArray<struct (string * SynExpr)> ()
        let searched = marked ()
        let rec call f =
            match bare f with
            | Path [ i ] -> names.Add i.idText |> ignore
            | Indexing (table, _)
            | SynExpr.DotIndexedGet (objectExpr = table) -> call table
            // a member, or a lambda, which holds its own calls
            | Path _
            | SynExpr.DotGet _
            | SynExpr.Lambda _
            | SynExpr.MatchLambda _ -> ()
            // f a in f a b, which is a call of its own
            | SynExpr.App (isInfix = false) as f when (match f with Infix _ -> false | _ -> true) -> ()
            // any name in it may be the function, as in (if c then f else g) x
            | f ->
                if searched.Add f then
                    for o in everything (fun o -> not (o :? SynExpr) || searched.Add o) f do
                        match o with
                        | :? SynExpr as e -> (match e with Path [ i ] -> names.Add i.idText |> ignore | _ -> ())
                        | _ -> ()
        let gives value pattern = for name in patternNames true pattern do sources.Add (struct (name, value))
        for o in Seq.append [ box body ] (everything (fun _ -> true) body) do
            match o with
            | :? SynExpr as e ->
                match e with
                | Infix (("op_PipeRight" | "op_PipeRight2" | "op_PipeRight3"), arg, f)
                | Infix (("op_PipeLeft" | "op_PipeLeft2" | "op_PipeLeft3"), f, arg) ->
                    call f
                    if takesFunction f then call arg
                | Infix (op, _, _) -> names.Add op |> ignore
                // f[1] may be a call, unless f's type says that it is an index
                | Indexing (Path [ i ], _) when plain.Value.Contains i.idText -> ()
                | SynExpr.App (isInfix = false; funcExpr = f; argExpr = arg) ->
                    call f
                    if takesFunction f then call arg
                | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = [ i ]); expr = value) -> sources.Add (struct (i.idText, value))
                | SynExpr.Match (expr = x; clauses = cs)
                | SynExpr.MatchBang (expr = x; clauses = cs) -> for SynMatchClause (pat = p) in cs do gives x p
                | SynExpr.ForEach (pat = p; enumExpr = xs) -> gives xs p
                | _ -> ()
            | :? SynBinding as binding when not (hasArgs binding) ->
                let (SynBinding (headPat = head; expr = value)) = binding
                gives value head
            | _ -> ()
        names, sources
    // the values that may be a function the body calls: what they were made
    // of, as o in let f = add o, a call may reach. So are the values of the names in them
    let kept =
        let kept = marked ()
        let valuesOf = Collections.Generic.Dictionary<string, ResizeArray<SynExpr>> ()
        for struct (name, value) in sources do (getOrAdd valuesOf name ResizeArray).Add value
        let pending = Collections.Generic.Stack<string> called
        let read = marked ()
        while pending.Count > 0 do
            let name = pending.Pop ()
            match valuesOf.TryGetValue name with
            | true, values ->
                valuesOf.Remove name |> ignore
                for value in values do
                    mark kept value
                    if read.Add value then
                        for o in Seq.append [ box value ] (everything (fun o -> not (o :? SynExpr) || read.Add o) value) do
                            match o with
                            | :? SynExpr as e ->
                                match e with
                                | Path (i :: _) -> pending.Push i.idText
                                // a table that gives a function called
                                | Indexing (Path [ i ], _)
                                | SynExpr.DotIndexedGet (objectExpr = Path [ i ]) -> called.Add i.idText |> ignore
                                | _ -> ()
                            | _ -> ()
            | _ -> ()
        kept
    let hasLazy = lazy (everything (fun _ -> true) body |> Seq.exists (function :? SynExpr as e -> e.IsLazy | _ -> false))
    /// May following ids run a lazy's code of the body?
    let runsLazy (ids: Ident list) = ids |> List.exists (fun i -> i.idText = "Value") && hasLazy.Value
    // f (name = value) hands on value, which reads as compared
    let named = marked ()
    // patterns Match has told of within an enclosing one, those given to an active pattern apart: it tells more of them
    let givenActive, givenOther, givenLazy = marked (), marked (), marked ()
    let argumentsOf (arg: SynExpr) =
        match withoutParens arg with
        | SynExpr.Tuple (exprs = args) -> args
        | arg -> [ arg ]
        |> List.iter (mark named)
    let tell access place = b.Tell (access, place)
    let outside (name: string) = Terms.Outside (Terms.label name)
    let changesThis () = tell Access.Mutates Terms.Instance
    /// Is op an operator of FSharp.Core's, which neither the file nor the body binds anew?
    let isStandard op = known.Meaning op = Meaning.Unknown && not (locals.Contains op)
    let isOwner (i: Ident) = known.Owners.Contains i.idText || isGlobal i.idText
    /// The latest unfinished node hands on a function that may change this whenever it runs.
    let handsOn () =
        b.RunsLater ()
        changesThis ()
    /// Tells what the node does to what a path names.
    let touch (at: SynExpr option) (ids: Ident list) (purpose: Purpose) =
        let first, rest = List.head ids, List.tail ids
        let name = first.idText
        let read place =
            tell Access.Reads place
            if purpose <> Read then tell Access.Mutates place
        let assigns = purpose = Assign
        // a value handed on, which may be a function
        let handed = purpose = Read && (at |> Option.forall (used.Contains >> not))
        let hasLeaf = match at with Some (SynExpr.LongIdent _) -> not rest.IsEmpty | _ -> true
        if locals.Contains name && hasLeaf then
            // its leaf tells the read, and what else the name may stand for
            if purpose <> Read then
                tell (if assigns && rest.IsEmpty then Access.Rebinds else Access.Mutates) (Terms.LocalAt (offset first.idRange.Start))
            if handed && rest.IsEmpty && (own.Contains name && called.Contains name || boundTo first = Some LocalFunction) then handsOn ()
        match boundTo first with
        | Some Instance ->
            match rest with
            | [] -> read Terms.Instance
            | m :: further ->
                read (outside m.idText)
                if assigns && further.IsEmpty then changesThis ()
                if handed && further.IsEmpty && not (fields.Qualified.Contains m.idText) then handsOn ()
        | Some (Another | LocalFunction) when locals.Contains name && hasLeaf -> ()
        | Some (Another | LocalFunction as bound) ->
            // a local this body captures, or one its term has no binder of:
            // other code reaches it as it does a field
            read (outside name)
            tell Access.Reads Terms.Instance
            if locals.Contains name then read (Terms.LocalNamed (Terms.label (Terms.localText name)))
            if handed && rest.IsEmpty && bound = LocalFunction then handsOn ()
        | None when name = "base" || isOwner first && not (rest.IsEmpty && known.Meaning name <> Meaning.Unknown && known.Meaning name <> Meaning.Class) ->
            read Terms.Instance
            if handed && not (known.HoldsNoFunction (List.last ids).idText) then handsOn ()
        // what a function of FSharp.Core's or a case is, no code changes
        | None when rest.IsEmpty && purpose = Read && (isCore name || isCase name) -> ()
        | None ->
            read (outside name)
            if rest.IsEmpty then
                if assigns then changesThis ()
                if handed && not (known.HoldsNoFunction name) then handsOn ()
    /// The arguments an active pattern may be given, all but the last if not
    /// that too, though they read as names it binds.
    let givenTo (name: string) (args: SynPat list) =
        if args.Length > 1 then List.take (args.Length - 1) args
        elif hasAny Meaning.ActivePattern (known.Meaning name) || not (isCase name) then args
        else []
    /// Tells that the node assigns target, or changes what it holds. Whatever gives a target no path starts may hand on any of its operands.
    let change (target: SynExpr) (purpose: Purpose) : Conduct =
        match startOf target with
        | Some (at, ids, more) when not (lambdaStarts.Contains at) ->
            touch (Some at) ids (if more then Change else purpose)
            Assumed Setter
        | _ -> Unseen
    /// What applying f to one argument does, beside what its operands do.
    let calls (f: SynExpr) : Conduct =
        let f = bare f
        match f with
        | _ when lambdaStarts.Contains f -> Unseen
        | Path [ i ] when i.idText.StartsWith "op_" ->
            if plainOperators.Contains i.idText && isStandard i.idText then Assumed Assumption.Operator
            else
                changesThis ()
                Unseen
        | Path [ i ] ->
            let name = i.idText
            let isLocal = locals.Contains name || (boundTo i).IsSome
            if not isLocal && compileTime.Contains name && known.Meaning name = Meaning.Unknown then Naming
            elif not isLocal && (isCase name || pureCore.Contains name && isCore name) then Plain
            else
                if isLocal || not (isCore name) then changesThis ()
                if not isLocal && isCore name then
                    if name = "raise" || failers.Contains name then b.Exit Exits.Throws
                    elif name = "reraise" then b.Exit (Exits.Throws ||| Exits.Rethrows)
                Unseen
        | Path ids ->
            if delegateCalls.Contains (List.last ids).idText || ids.Length = 2 && not (locals.Contains ids.Head.idText) && boundTo ids.Head = Some Instance then changesThis ()
            Unseen
        | SynExpr.DotGet (longDotId = SynLongIdent (id = ids)) ->
            if not ids.IsEmpty && delegateCalls.Contains (List.last ids).idText then changesThis ()
            Unseen
        // a function a table holds
        | Indexing _ ->
            changesThis ()
            Unseen
        // the application of the first argument tells
        | SynExpr.App _ -> Unseen
        | _ ->
            changesThis ()
            Unseen
    /// Can the file tell that a function handed on changes nothing its own
    /// code doesn't tell of? A lambda's does.
    let isSeen (f: SynExpr) =
        match bare f with
        | SynExpr.Lambda _
        | SynExpr.MatchLambda _
        | SynExpr.DotLambda _ -> true
        | Path [ i ] when not (isBodyOwn i) && isCase i.idText -> true
        | Path [ i ] when i.idText.StartsWith "op_" -> plainOperators.Contains i.idText && isStandard i.idText
        | SynExpr.App (isInfix = true; funcExpr = Path [ op ]) -> plainOperators.Contains op.idText && isStandard op.idText
        | f ->
            // string or List.map string, but neither (|>), which calls what it
            // is given next, nor List.head handlers, which gives what it was given
            applied f |> Option.exists (fun (taking, given) -> given < taking.Count && taking.Functions |> Set.forall (fun i -> i < given))
    /// Tells what a function of FSharp.Core's may do when f gives it arg: call
    /// arg, or have given a function that is what gets it, as in List.head handlers 1.
    let gives (f: SynExpr) (arg: SynExpr) =
        match applied f with
        | Some (taking, given) when given >= taking.Count && not taking.Formats || taking.Functions.Contains given && not (isSeen arg) -> handsOn ()
        | _ -> ()
    /// What an operator applied to its operands does.
    let operates (e: SynExpr) (op: string) (left: SynExpr) (right: SynExpr) : Conduct =
        if op = assignsRef && isStandard op then
            using left
            change left Change
        elif plainOperators.Contains op && isStandard op then
            using left
            if not (op = "op_Equality" && named.Contains e) then using right
            Assumed Assumption.Operator
        elif op = "op_PipeLeft" && isStandard op then
            using left
            gives left right
            calls left
        else
            // it may call either
            changesThis ()
            Unseen
    let restOf (e: SynExpr) =
        match e with
        | SynExpr.Sequential (expr2 = rest)
        | SynExpr.LetOrUse { Body = rest } -> Some rest
        | _ -> None
    /// Where e's value goes when it is that of what holds it.
    let results (e: SynExpr) =
        match e with
        | SynExpr.IfThenElse (thenExpr = t; elseExpr = f) -> t :: Option.toList f
        | SynExpr.Match (clauses = cs)
        | SynExpr.MatchBang (clauses = cs) -> cs |> List.map (fun (SynMatchClause (resultExpr = r)) -> r)
        | SynExpr.LetOrUse { Body = body } -> [ body ]
        | SynExpr.Sequential (expr2 = e) -> [ e ]
        | _ -> []

    /// Tells what e's code keeps from the code around it, its parts all built.
    let contain (e: SynExpr) =
        match e with
        | SynExpr.Lambda _
        | SynExpr.MatchLambda _
        | SynExpr.DotLambda _
        | SynExpr.Lazy _
        | SynExpr.Quote _ -> b.Contain (Exits.Leaves ||| Exits.Throws ||| Exits.Rethrows ||| Exits.MayThrow)
        | SynExpr.ObjExpr (argOptions = args) ->
            b.Contain (Exits.Leaves ||| Exits.Throws ||| Exits.Rethrows ||| Exits.MayThrow)
            if args.IsSome then b.Exit Exits.MayThrow
        | SynExpr.ComputationExpr _
        | SynExpr.ArrayOrListComputed _ -> b.Contain Exits.Leaves
        | SynExpr.TryWith _ -> b.Contain Exits.Rethrows
        | _ when (restOf e).IsSome && not (rests.Contains e || yields.Contains e) -> b.Contain Exits.Leaves
        | _ -> ()

    /// A name's leaf among the locals: what it stands for where it isn't the body's own.
    member _.Leaf (node: int, i: Ident) =
        let name = i.idText
        match boundTo i with
        | Some Instance -> b.NamesMember (node, Terms.Instance)
        | Some (Another | LocalFunction) -> if not (own.Contains name) then b.MayCapture (node, Terms.label name)
        | None -> b.NamesMember (node, outside name)

    /// Tells what e's own code does, its node just added.
    member _.Enter (e: SynExpr) =
        if yields.Contains e then
            match e with
            | SynExpr.TryWith (tryExpr = body; withCases = cs) -> body :: (cs |> List.map (fun (SynMatchClause (resultExpr = r)) -> r)) |> List.iter (mark yields)
            | SynExpr.TryFinally (tryExpr = body)
            | SynExpr.While (doExpr = body)
            | SynExpr.WhileBang (doExpr = body)
            | SynExpr.For (doBody = body)
            | SynExpr.ForEach (bodyExpr = body) -> mark yields body
            | SynExpr.Sequential (expr1 = x; expr2 = y)
            | SynExpr.SequentialOrImplicitYield (expr1 = x; expr2 = y) ->
                mark yields x
                mark yields y
            | SynExpr.LongIdentSet _ | SynExpr.DotSet _ | SynExpr.Set _ | SynExpr.DotIndexedSet _ | SynExpr.NamedIndexedPropertySet _
            | SynExpr.DotNamedIndexedPropertySet _ | SynExpr.Do _ | SynExpr.DoBang _ | SynExpr.Const (constant = SynConst.Unit) -> ()
            | _ ->
                match results e with
                | [] -> leaving.Add e |> ignore
                | ends -> ends |> List.iter (mark yields)
        match restOf e with
        | Some rest -> mark rests rest
        // the last of a chain gives its value, as a return does
        | None -> if rests.Contains e then leaving.Add e |> ignore
        // an operator has no leaf of its own
        let readsOperator op = if locals.Contains op then tell Access.Reads (Terms.LocalNamed (Terms.label (Terms.localText op)))
        match e with
        | Infix (op, _, _) -> readsOperator op
        | SynExpr.App (isInfix = true; funcExpr = Path [ op ]) -> readsOperator op.idText
        | _ -> ()
        let isTail = tails.Contains e
        if isTail then
            results e |> List.iter (mark tails)
            match e with
            | SynExpr.App (argExpr = SynExpr.ComputationExpr _ as body)
            | SynExpr.Upcast (expr = body)
            | SynExpr.InferredUpcast (expr = body) -> mark tails body
            | _ -> ()
        let conduct =
            match e with
            | _ when lambdaStarts.Contains e -> Plain
            | Path ids ->
                match e with
                | SynExpr.DotGet (expr = t) -> using t
                | _ -> ()
                touch (Some e) ids Read
                if ids.Length > 1 && runsLazy ids then Unseen else Plain
            | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = ids)) ->
                touch None ids Assign
                if runsLazy ids then Unseen else Assumed Setter
            | SynExpr.NamedIndexedPropertySet (longDotId = SynLongIdent (id = ids)) ->
                // its path has no leaf of its own
                if locals.Contains ids.Head.idText then
                    let place = Terms.LocalNamed (Terms.label (Terms.localText ids.Head.idText))
                    tell Access.Reads place
                    tell Access.Mutates place
                    if not (own.Contains ids.Head.idText) then
                        tell Access.Mutates (outside ids.Head.idText)
                        changesThis ()
                else touch None ids Change
                if runsLazy ids then Unseen else Assumed Setter
            | SynExpr.DotSet (targetExpr = target; longDotId = SynLongIdent (id = ids))
            | SynExpr.DotNamedIndexedPropertySet (targetExpr = target; longDotId = SynLongIdent (id = ids)) ->
                using target
                let changing = change target Change
                if runsLazy ids then Unseen else changing
            | SynExpr.DotIndexedSet (objectExpr = target) ->
                using target
                change target Change
            | SynExpr.Set (targetExpr = target) ->
                using target
                change target Assign
            | SynExpr.AddressOf (expr = target) ->
                using target
                change target Assign
            | Indexing (f, _) when isFunction f ->
                using f
                calls f
            | Indexing (xs, index) ->
                using xs
                using index
                Assumed Getter
            | Infix ("op_PipeRight", x, f) when isStandard "op_PipeRight" ->
                using f
                gives f x
                calls f
            | Infix (op, left, right) -> operates e op left right
            | SynExpr.App (isInfix = true; funcExpr = Path [ op ] as f) when plainOperators.Contains op.idText && isStandard op.idText ->
                using f
                Assumed Assumption.Operator
            | SynExpr.New (targetType = t; expr = arg) ->
                argumentsOf arg
                if typePath t |> List.exists (fun i -> known.Owners.Contains i.idText) then changesThis ()
                Unseen
            | SynExpr.App (funcExpr = f; argExpr = arg) ->
                using f
                argumentsOf arg
                gives f arg
                let conduct = calls f
                match conduct with
                | Assumed Assumption.Operator -> using arg
                | _ -> ()
                conduct
            | SynExpr.ForEach (enumExpr = xs) ->
                using xs
                match bare xs with
                | SynExpr.IndexRange _ -> Plain
                | _ -> Unseen
            | SynExpr.IfThenElse (ifExpr = c)
            | SynExpr.While (whileExpr = c) ->
                using c
                Plain
            | SynExpr.Assert (expr = c) ->
                using c
                b.Exit Exits.MayThrow
                Plain
            | SynExpr.Match (expr = x; clauses = cs) ->
                if not (cs |> List.exists (fun (SynMatchClause (pat = p)) -> (caughtName p).IsSome)) then using x
                if not (coverAll (fun case -> known.Meaning case = Meaning.Unknown) cs) then b.Exit Exits.MayThrow
                Plain
            | SynExpr.DotGet (expr = x; longDotId = SynLongIdent (id = ids)) ->
                // this's method, handed on through a cast of it
                match castName x with
                | Some i when not (used.Contains e) && boundTo i = Some Instance -> handsOn ()
                | _ -> ()
                using x
                if runsLazy ids then Unseen else Assumed Getter
            | SynExpr.Sequential (expr1 = x) ->
                using x
                Plain
            | SynExpr.LetOrUse l ->
                for binding in l.Bindings do
                    if l.IsUse || l.IsBang then runs.Add binding |> ignore
                    if l.IsBang then awaits.Add binding |> ignore
                Plain
            | SynExpr.YieldOrReturn _
            | SynExpr.YieldOrReturnFrom _
            | SynExpr.DoBang _
            | SynExpr.MatchBang _
            | SynExpr.WhileBang _ ->
                // the builder, and whoever gets control meanwhile, may change this
                changesThis ()
                match e with
                | SynExpr.YieldOrReturn _
                | SynExpr.YieldOrReturnFrom _ -> b.Exit Exits.Leaves
                | _ -> ()
                Unseen
            | SynExpr.ComputationExpr (expr = body) ->
                mark yields body
                // nothing of the body runs beside what it ends with
                if not isTail then b.RunsLater ()
                Plain
            | SynExpr.ArrayOrListComputed (expr = body) ->
                mark yields body
                Plain
            | SynExpr.DotLambda (expr = body) ->
                let rec start (e: SynExpr) =
                    match e with
                    | SynExpr.App (funcExpr = e)
                    | SynExpr.TypeApp (expr = e)
                    | SynExpr.DotGet (expr = e)
                    | SynExpr.DotIndexedGet (objectExpr = e) -> start e
                    | e -> e
                lambdaStarts.Add (start body) |> ignore
                b.RunsLater ()
                Plain
            | SynExpr.ObjExpr (argOptions = args) ->
                b.RunsLater ()
                args |> Option.iter (fst >> argumentsOf)
                if args.IsSome then Unseen else Plain
            | SynExpr.Lambda _
            | SynExpr.MatchLambda _
            | SynExpr.Lazy _
            | SynExpr.Quote _ ->
                b.RunsLater ()
                Plain
            | _ -> IReadOnlyDictionary.tryGetValue (caseOf e).Case conducts |> Option.defaultValue Unseen
        b.Conduct conduct
        if kept.Contains e then b.RunsLater ()
        if seenLast e then b.SeenLast ()

    /// Tells how e's node may leave, its parts all built.
    member _.Leave (e: SynExpr) =
        contain e
        if leaving.Contains e then b.Exit Exits.Leaves

    /// Tells what a value's binding does, its node just added.
    member _.Bind (SynBinding (headPat = head) as binding) =
        if awaits.Contains binding then changesThis ()
        if runs.Contains binding then b.Conduct Unseen
        if not (alwaysMatches head) then
            match head with
            | SynPat.LongIdent (longDotId = SynLongIdent (id = [ _ ]); argPats = SynArgPats.Pats []) -> ()
            | _ -> b.Exit Exits.MayThrow
        // a capitalized name has no binder in the term
        for name in patternNames true head do
            if Char.IsUpper name[0] then
                tell Access.Declares (Terms.LocalNamed (Terms.label (Terms.localText name)))
                tell Access.Mutates (outside name)
            elif not (hasArgs binding) && (memberKindOf binding).IsNone then b.Hides (Terms.label (Terms.localText name))

    /// Tells what a pattern's own code does, its node just added.
    member _.Match (p: SynPat) =
        match p with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = ids); argPats = SynArgPats.Pats (_ :: _ as args)) ->
            let name = (List.last ids).idText
            let forces = name = "Lazy" && hasLazy.Value
            if forces then b.Conduct Unseen
            let isActive = args.Length > 1 || hasAny Meaning.ActivePattern (known.Meaning name)
            let arguments = givenTo name args
            // A forced lazy needs reads below its Unseen node. An enclosing
            // force already covers nested forces, but not active-pattern writes.
            let isNew (o: obj) =
                if not (o :? SynPat) then true
                elif isActive then givenActive.Add o
                elif forces then givenLazy.Add o
                else not (givenActive.Contains o) && givenOther.Add o
            for o in arguments |> Seq.filter isNew |> Seq.collect (fun p -> Seq.append [ box p ] (everything isNew p)) do
                match o with
                | :? SynPat as p ->
                    match p with
                    | SynPat.Named (ident = SynIdent (i, _))
                    | SynPat.LongIdent (longDotId = SynLongIdent (id = i :: _)) ->
                        let places =
                            [ Terms.LocalNamed (Terms.label (Terms.localText i.idText))
                              if isActive || known.Meaning i.idText <> Meaning.Unknown then outside i.idText ]
                        List.iter (tell Access.Reads) places
                        if isActive then
                            tell Access.Reads Terms.Instance
                            List.iter (tell Access.Mutates) places
                            changesThis ()
                    | _ -> ()
                | _ -> ()
        | _ -> ()

    /// Tells what calling a local function, which has a term of its own, may do.
    /// Its text has these names, each at a line and column.
    member _.Helper (SynBinding (headPat = head) as helper, names: struct (string * SourcePosition) seq) =
        b.RunsLater ()
        changesThis ()
        let place name = Terms.LocalNamed (Terms.label (Terms.localText name))
        headName head |> Option.iter (fun name -> tell Access.Declares (place name))
        let whole = helper.RangeOfBindingWithRhs
        // what a pattern in it is given may be a name of the code around it
        let given =
            lazy
                (let heads = marked ()
                 [ for o in everything (fun _ -> true) helper do
                       match o with
                       | :? SynBinding as binding -> (let (SynBinding (headPat = p)) = binding in heads.Add p |> ignore)
                       | :? SynPat as p when not (heads.Contains p) && not (Object.ReferenceEquals (p, head)) ->
                           match p with
                           | SynPat.LongIdent (longDotId = SynLongIdent (id = ids); argPats = SynArgPats.Pats (_ :: _ as args)) ->
                               yield! givenTo (List.last ids).idText args |> Seq.collect (patternNames true)
                           | _ -> ()
                       | _ -> () ]
                 |> Set.ofList)
        let isItsOwn name position =
            Dictionary.tryGetValue name binders
            |> Option.exists (fun spans -> spans.IsWithin (whole, position) && not (given.Value.Contains name))
        [ for struct (name, position) in names do if locals.Contains name && not (isItsOwn name position) then name ]
        |> List.distinct
        |> List.iter (place >> tell Access.Mutates)

let private rewrites =
    let infix op = Terms.label (Terms.madeUp Terms.MadeUp.Infix (PrettyNaming.CompileOpName op))
    let applied name = Canonical.Node (Terms.label (nameof SynExpr.App), [ Canonical.Node (Terms.label (Terms.labelOf (nameof SynExpr.Ident) name), []); Canonical.Slot Canonical.Role.Operand ])
    let isNull = { Canonical.Comparison = infix "="; Canonical.Spellings = [ applied (nameof isNull) ] }
    Canonical.rewrites
        { Flipped = [ infix ">", infix "<"; infix ">=", infix "<=" ]
          Negations = [ infix "=", infix "<>" ]
          Not = [ applied (nameof not) ]
          Null = Terms.label (nameof SynExpr.Null)
          IsNull = isNull
          IsNotNull = { isNull with Comparison = infix "<>"; Spellings = [] }
          Compound = None
          Ifs =
            [ Canonical.Node (
                  Terms.label (nameof SynExpr.IfThenElse),
                  [ Canonical.Slot Canonical.Role.Condition; Canonical.Slot Canonical.Role.Then; Canonical.Slot Canonical.Role.Else ]
              ) ]
          Complements = [ infix "<>", infix "=" ] }

[<RequireQualifiedAccess>]
type private HolePosition = Fixed | Replaceable

[<RequireQualifiedAccess>]
type private SequenceKind = Statements | Elements

[<Struct>]
type private Traversal = { Position: HolePosition; Sequence: SequenceKind }

/// A definition's body as a term: parentheses and pipes seen through, locals
/// as locals, a lambda as written rather than as the compiler desugars it.
let private termOf (ctx: Context) (locals: Set<string>) (parameters: SynPat list) (helpers: range list) (body: SynExpr) =
    let b = Terms.Builder ()
    let offset (p: pos) =
        let line = p.Line - 1
        if line < 0 || line >= ctx.LineStarts.Length then 0 else ctx.LineStarts[line] + p.Column
    let spanOf (r: range) =
        let start = offset r.Start
        ValueSome { OffsetSpan.Offset = start; OffsetSpan.Length = max 0 (offset r.End - start) }
    let effects = Effector (b, ctx.Known, ctx.Fields, ctx.Binders, locals, parameters, offset, body)
    /// Adds an expression's node and tells what its own code does.
    let enter (e: SynExpr) =
        let node = b.Add (spanOf e.Range)
        effects.Enter e
        node
    let leaf text (r: range) flags =
        let node = b.Add (spanOf r)
        b.Finish (node, Terms.label text, 0, flags)
    /// The leaf of a name that may be a local's, which the expression e is, if it is one alone.
    let localLeaf (e: SynExpr option) (i: Ident) flags =
        let node = match e with Some e -> enter e | None -> b.Add (spanOf i.idRange)
        effects.Leaf (node, i)
        Option.iter effects.Leave e
        b.Finish (node, Terms.label (Terms.localText i.idText), 0, TermFlags.Local ||| flags)
    let isHelper (o: obj) =
        match o with
        | :? SynBinding as h -> helpers |> List.exists (fun r -> Range.equals r h.RangeOfBindingWithRhs)
        | _ -> false
    // names helpers use: the term leaves them out, so a local they capture
    // would look unused
    let captured =
        helpers
        |> Seq.collect (namesWithin ctx.Lines)
        |> Seq.map (fun (struct (name, _)) -> Terms.label (Terms.localText name))
        |> Set.ofSeq
    // marks the binding at node, of a let that starts at start, as one that can
    // move with the code after it: unless a helper captures what it declares, or
    // its value reads a local its name shadows
    let declares node start (SynBinding (headPat = head) as binding) =
        let names = b.LocalsBefore (node, offset head.Range.End) |> List.filter (fun (struct (_, _, _, binder)) -> binder)
        let label (struct (_, l, _, _)) = l
        let left = names |> List.map label |> Set.ofList
        let shadows = left |> Set.exists (fun l -> b.Uses (l, node) > (names |> List.filter (label >> (=) l) |> List.length))
        if not (left.IsEmpty || shadows || hasArgs binding) && (Set.intersect left captured).IsEmpty then
            b.Span (node, { OffsetSpan.Offset = start; OffsetSpan.Length = offset binding.RangeOfBindingWithRhs.End - start })
            b.Mark (node, TermFlags.Declares)
            for struct (i, _, _, _) in names do b.Mark (i, TermFlags.Outlives)
    let ordinary = { Position = HolePosition.Fixed; Sequence = SequenceKind.Statements }
    let replaceable = { ordinary with Position = HolePosition.Replaceable }
    // Returns whether the subtree needs a computation expression.
    let rec build context (o: obj) : bool =
        LargeStack.guard ()
        let hole = context.Position = HolePosition.Replaceable
        let holeFlag = if hole then TermFlags.Hole else TermFlags.None
        match o with
        | :? SynExpr as e ->
            match e with
            | SynExpr.Paren (expr = inner) -> buildAt context.Position e.Range inner
            | SynExpr.Ident ident when locals.Contains ident.idText ->
                localLeaf (Some e) ident holeFlag
                false
            | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = [ target ]); expr = value) when locals.Contains target.idText ->
                // the local written to is no hole: a method pulled out can't assign the caller's
                let node = enter e
                localLeaf None target TermFlags.None
                let inCe = build replaceable value
                effects.Leave e
                b.Finish (node, Terms.label (string Terms.MadeUp.LocalSet), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = first :: rest); expr = value) when locals.Contains first.idText && not rest.IsEmpty ->
                let node = enter e
                localLeaf None first TermFlags.Hole
                let inCe = build replaceable value
                effects.Leave e
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.DotSet (rest |> List.map _.idText |> String.concat ".")), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.LongIdent (longDotId = SynLongIdent (id = first :: rest)) when locals.Contains first.idText && not rest.IsEmpty ->
                let node = enter e
                localLeaf None first TermFlags.Hole
                effects.Leave e
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.DotGet (rest |> List.map _.idText |> String.concat ".")), 1, holeFlag ||| (if hole then TermFlags.Root else TermFlags.None))
                false
            | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (isInfix = true; funcExpr = (SynExpr.Ident _ | SynExpr.LongIdent _ as op); argExpr = x); argExpr = f) when isPipe op ->
                let node = enter e
                let j1 = build ordinary f
                let j2 = build replaceable x
                let inCe = j1 || j2
                effects.Leave e
                b.Finish (node, Terms.label (nameof SynExpr.App), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (isInfix = true; funcExpr = (SynExpr.Ident _ | SynExpr.LongIdent _ as op); argExpr = x); argExpr = y) ->
                // an operator and its operands as one node, as C# has them
                let node = enter e
                let left = build replaceable x
                let right = build replaceable y
                let inCe = left || right
                effects.Leave e
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.Infix (operatorName op)), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | _ -> structural context (Some e.Range) o
        | :? SynPat as p ->
            match p with
            | SynPat.Named (ident = SynIdent (ident, _)) ->
                leaf (Terms.localText ident.idText) p.Range (TermFlags.Local ||| TermFlags.Binder)
                false
            | SynPat.LongIdent (longDotId = SynLongIdent (id = [ ident ]); argPats = SynArgPats.Pats []) when Char.IsLower ident.idText[0] ->
                leaf (Terms.localText ident.idText) p.Range (TermFlags.Local ||| TermFlags.Binder)
                false
            | SynPat.Paren (pat = inner) -> build ordinary inner
            | _ -> structural ordinary (Some p.Range) o
        | _ -> structural ordinary None o
    and buildAt position (r: range) (inner: SynExpr) =
        match inner with
        | SynExpr.Paren (expr = deeper) -> buildAt position r deeper
        | _ -> build { ordinary with Position = position } inner
    and structural context (r: range option) (o: obj) =
        let elements = context.Sequence = SequenceKind.Elements
        let hole = context.Position = HolePosition.Replaceable
        let node = b.Add (option spanOf ValueNone r)
        match o with
        | :? SynExpr as e -> effects.Enter e
        | :? SynBinding as binding -> effects.Bind binding
        | :? SynPat as p -> effects.Match p
        | _ -> ()
        let info = caseOf o
        let words = Text.StringBuilder (info.Case)
        let mutable count = 0
        let mutable inCe = ceOnly.Contains info.Case || isBang o
        let chain = info.Case = nameof SynExpr.Sequential || info.Case = nameof SynExpr.LetOrUse
        let rec field (name: string) (v: obj) =
            match v with
            | null -> ()
            | :? Ident as i ->
                if info.Case = nameof SynExpr.For && name = "ident" then
                    leaf (Terms.localText i.idText) i.idRange (TermFlags.Local ||| TermFlags.Binder)
                    count <- count + 1
                else words.Append(' ').Append (i.idText) |> ignore
            | :? SynLongIdent as l -> words.Append(' ').Append (l.LongIdent |> List.map _.idText |> String.concat ".") |> ignore
            | :? SynConst as c -> words.Append(' ').Append (constText (rangeText ctx.Lines) c) |> ignore
            | :? SynType as t -> words.Append(' ').Append (rangeText ctx.Lines t.Range) |> ignore
            | :? string as s -> words.Append(' ').Append (s) |> ignore
            | :? bool as x -> if x then words.Append(' ').Append (name) |> ignore
            | :? SynBinding as h when isHelper v ->
                let node = b.Add (spanOf h.RangeOfBindingWithRhs)
                effects.Helper (h, namesWithin ctx.Lines h.RangeOfBindingWithRhs)
                b.Finish (node, Terms.label (string Terms.MadeUp.Helper), 0, TermFlags.None)
                count <- count + 1
            | _ ->
                let t = v.GetType ()
                if silent t || t.IsEnum then ()
                elif generic t || FSharpType.IsTuple t then
                    match v with
                    | :? Collections.IEnumerable as xs when generic t -> for x in xs do field name x
                    | _ -> for x in readerFor t v do field name x
                elif isSyntax t then
                    if not (v :? SynExpr || v :? SynPat) && wordOnly v then
                        let inner = caseOf v
                        let said = inner.Read v |> Array.filter (fun f -> not (isNull f) && not (silent (f.GetType ())))
                        if said.Length = 0 then words.Append(' ').Append (inner.Case) |> ignore
                        else for f in said do field name f
                    else
                        let childHole = (v :? SynExpr) && not (nameOnly.Contains (info.Case, name))
                        let child = b.Count
                        let childContext =
                            { Position = if childHole then HolePosition.Replaceable else HolePosition.Fixed
                              Sequence = if info.Case = nameof SynExpr.ArrayOrListComputed || (elements && chain) then SequenceKind.Elements else SequenceKind.Statements }
                        let c = build childContext v
                        if outOfReach.Contains (info.Case, name) then b.OutOfReach child
                        match o, v with
                        | (:? SynExpr as e), (:? SynBinding as binding) when not c && movableLet e ->
                            declares child (offset e.Range.Start) binding
                        | _ -> ()
                        count <- count + 1
                        if not (ceScopes.Contains info.Case) then inCe <- inCe || c
        match o, info.Case with
        | (:? SynExpr as e), nameof SynExpr.Lambda ->
            match e with
            | SynExpr.Lambda (parsedData = Some (pats, lambdaBody)) ->
                for p in pats do field "pat" p
                field "body" lambdaBody
            | _ -> Array.iter2 field info.Names (info.Read o)
        | _ -> Array.iter2 field info.Names (info.Read o)
        match o with
        | :? SynExpr as e -> effects.Leave e
        | _ -> ()
        let root = (o :? SynExpr) && hole && not inCe
        let sequence = if chain && not elements then TermFlags.Sequence else TermFlags.None
        let isScope =
            scopes.Contains info.Case
            || (match o with
                | :? SynBinding as binding -> (memberKindOf binding).IsSome
                | _ -> false)
        let scope = if isScope then TermFlags.Scope else TermFlags.None
        b.Finish (node, Terms.label (string words), count, (if hole then TermFlags.Hole else TermFlags.None) ||| (if root then TermFlags.Root else TermFlags.None) ||| sequence ||| scope)
        inCe && not (ceScopes.Contains info.Case)
    /// Does a syntax value hold only words: no expression or pattern, at any depth?
    and wordOnly (v: obj) =
        let rec said (f: obj) =
            match f with
            | null
            | :? Ident | :? SynLongIdent | :? SynConst | :? SynType | :? string | :? bool -> true
            | :? SynExpr | :? SynPat -> false
            | _ ->
                let t = f.GetType ()
                if silent t then true
                elif generic t || FSharpType.IsTuple t then
                    match f with
                    | :? Collections.IEnumerable as xs -> xs |> Seq.cast<obj> |> Seq.forall said
                    | _ -> readerFor t f |> Array.forall said
                elif isSyntax t then (caseOf f).Read f |> Array.forall said
                else true
        (caseOf v).Read v |> Array.forall said
    try
        let top = b.Add ValueNone
        build replaceable body |> ignore
        b.Finish (top, Terms.label Terms.bodyText, 1, TermFlags.None)
        let t = Canonical.apply rewrites b.Term
        // code holding a helper would show it, though it was never compared
        let helper = Terms.label (string Terms.MadeUp.Helper)
        let before = Array.zeroCreate (t.Labels.Length + 1)
        for i in 0 .. t.Labels.Length - 1 do
            before[i + 1] <- before[i] + (if t.Labels[i] = helper then 1 else 0)
        let ends = Terms.ends t
        for i in 0 .. t.Labels.Length - 1 do
            if before[ends[i]] > before[i + 1] then
                t.Flags[i] <- t.Flags[i] &&& ~~~(TermFlags.Root ||| TermFlags.Declares)
        Some { t with Statements = Chained }
    // a term is only for abstraction search: a tree it can't read costs that
    // definition its term, not the file its metrics
    with _ -> None

/// The last name of a qualified one.
let private (|Qualified|_|) =
    function
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some (List.last ids)
    | _ -> None

let private nameUseAt (uses: NameUses) (i: Ident) = Dictionary.tryGetValue (startPosition i.idRange) uses

let private (|NameOf|_|) uses =
    function
    | SynExpr.App (isInfix = false; funcExpr = (SynExpr.Ident i | Qualified i); argExpr = named)
        when i.idText = "nameof" && nameUseAt uses i = None -> Some (stripTyped named)
    | _ -> None

/// Is body one call that passes on what it is given, applied or piped into?
/// Applying a type of the file constructs it, which is no call.
let private forwards (ctx: Context) (body: SynExpr) =
    let useAt = nameUseAt ctx.NameUses
    let rec isPath e =
        match e with
        | SynExpr.Ident _
        | SynExpr.LongIdent (isOptional = false) -> true
        | SynExpr.DotGet (expr = inner)
        | SynExpr.TypeApp (expr = inner)
        | SynExpr.Typed (expr = inner)
        | SynExpr.Upcast (expr = inner)
        | SynExpr.Downcast (expr = inner)
        | SynExpr.Paren (expr = inner) -> isPath inner
        | _ -> false
    let isLabel (i: Ident) = ctx.Labels.Contains (startPosition i.idRange)
    let rec isPlain e =
        LargeStack.guard ()
        match e with
        | SynExpr.Const _
        | SynExpr.Null _ -> true
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner)
        | SynExpr.AddressOf (expr = inner)
        | SynExpr.Upcast (expr = inner)
        | SynExpr.Downcast (expr = inner)
        | SynExpr.InferredUpcast (expr = inner)
        | SynExpr.InferredDowncast (expr = inner) -> isPlain inner
        | SynExpr.InterpolatedString (contents = parts) -> parts |> List.forall (function SynInterpolatedStringPart.String _ -> true | _ -> false)
        | SynExpr.Tuple (exprs = es) -> List.forall isPlain es
        | Infix ("op_Equality", SynExpr.Ident name, value) -> isLabel name && isPlain value
        | Infix ("op_Equality", SynExpr.LongIdent (isOptional = true), value) -> isPlain value
        | SynExpr.App (isInfix = false; funcExpr = SynExpr.Ident op; argExpr = SynExpr.Const _) when op.idText = "op_UnaryNegation" -> true
        | NameOf ctx.NameUses named -> isPath named
        | _ -> isPath e
    let rec isCallee e =
        match e with
        | SynExpr.Ident i -> useAt i = Some NameUse.Call
        | Qualified i -> useAt i = Some NameUse.Call
        | SynExpr.DotGet (expr = receiver; longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> isPath receiver && useAt (List.last ids) = Some NameUse.Call
        | SynExpr.TypeApp (expr = inner)
        | SynExpr.Typed (expr = inner)
        | SynExpr.Paren (expr = inner) -> isCallee inner
        | _ -> false
    let rec isApplied e =
        match e with
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner) -> isApplied inner
        | Infix (("op_PipeRight" | "op_PipeRight2" | "op_PipeRight3"), given, f)
        | Infix (("op_PipeLeft" | "op_PipeLeft2" | "op_PipeLeft3"), f, given)
        | SynExpr.App (isInfix = false; funcExpr = f; argExpr = given) -> isPlain given && isApplied f
        | _ -> isCallee e
    let rec isCall e =
        match e with
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner)
        | SynExpr.Upcast (expr = inner)
        | SynExpr.Downcast (expr = inner)
        | SynExpr.InferredUpcast (expr = inner)
        | SynExpr.InferredDowncast (expr = inner) -> isCall inner
        | SynExpr.App _ -> isApplied e
        | _ -> false
    isCall body

[<RequireQualifiedAccess>]
type private Visibility = Private | NonPrivate

let private visibilityOf binding = if isPrivateBinding binding then Visibility.Private else Visibility.NonPrivate

let private unitOf (ctx: Context) container kind visibility (b: SynBinding) : ParsedUnit =
    let (SynBinding (headPat = head; expr = body)) = b
    let attrLists = attributesOf b
    let r = b.RangeOfBindingWithRhs
    let name = headName head |> Option.defaultValue "<binding>"
    let helperRanges = helpersIn body |> List.map _.RangeOfBindingWithRhs
    let ts = ownTokens ctx r helperRanges
    let ofKind kinds = textsOfKind kinds ts
    let attrs = attributeNames b
    // without arguments, a name it binds is another's in its body, or a local bound there
    let locals = if hasArgs b then boundNames b |> Set.remove name else boundNames body
    // the name it declares, and the self identifier before it, aren't references
    let declared =
        match head with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = ids)) -> ids
        | SynPat.Named (ident = SynIdent (ident, _)) -> [ ident ]
        | _ -> []
        |> List.map (fun i -> startPosition i.idRange)
        |> Set.ofList
    let selves =
        match head with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = [ receiver; _ ])) when receiver.idText <> "_" -> Set.singleton receiver.idText
        | _ -> Set.empty
    let code = ts |> List.filter (inRange body.Range)
    let referring = ts |> List.filter (fun t -> not (declared.Contains t.Position))
    let testAttributes = attrs |> List.filter (isTestAttribute ctx.Marks SourceLanguage.FSharp)
    let parameters = paramCount b
    let roles = fieldRoles ctx code
    { Name = name
      Kind = (if testAttributes.IsEmpty then kind else DefinitionKind.Test)
      Container = container
      FieldOwner = ctx.Fields.Owner
      FieldReads = fieldReads roles
      FieldsDeclaredIn = Map.empty
      Span = sourceSpan r
      Helpers = helperRanges |> List.map (fun h -> (sourceSpan h).Lines)
      Params = parameters
      Private = (visibility = Visibility.Private)
      Pinned = not attrs.IsEmpty || overrides b || name.StartsWith "op_" || name.StartsWith "|"
      Fixture = isFixture SourceLanguage.FSharp kind name attrs
      Operators = ofKind [ Keyword; Operator ]
      Operands = ofKind [ Identifier; Literal; StringLiteral ]
      Decisions = decisions body
      Flow = bodyFlow b
      Lloc = 1 + lloc body
      Tokens = normalize locals (match ts |> List.skipWhile (fun t -> t.Text <> name) with _ :: rest -> rest | [] when not (hasArgs b) && (headName head).IsNone -> code | [] -> ts)
      BodyTokens = bodyTokens structure (locals + selves) ctx.Labels ctx.NameUses roles code
      Forwards = forwards ctx body
      Spellings = Map.empty
      Term = termOf ctx locals (parametersOf head) helperRanges body
      References = references locals referring
      TestFacts =
        if not testAttributes.IsEmpty then
            let text = rangeText ctx.Lines
            let own = attributeUses text attrLists
            Some
                { Id = testId ctx name
                  Attributes = testAttributes
                  Traits = own @ ctx.TypeAttributes |> List.map (fun (a, args) -> a, args |> List.map _.Text) |> traits SourceLanguage.FSharp
                  Kind = TestKind.FromParameters parameters
                  Invocations = testInvocations text [] body
                  Status = testStatus SourceLanguage.FSharp ctx.Marks own ctx.TypeAttributes
                  TimeoutMs = timeoutOf SourceLanguage.FSharp ctx.Marks own
                  Empty = isUnit body
                  Naming = DeclaredId
                  Source = text (attrLists |> List.map _.Range |> List.fold Range.unionRanges r) }
        else None }

/// A binding and the helpers in it, as units.
let rec private unitsOf (ctx: Context) container kind visibility (b: SynBinding) : ParsedUnit list =
    let (SynBinding (headPat = head; expr = body)) = b
    let name = headName head |> Option.defaultValue "<binding>"
    let display = if container = "" then name else container + "." + name
    unitOf ctx container kind visibility b :: (helpersIn body |> List.collect (unitsOf ctx display DefinitionKind.LocalFunction Visibility.Private))

// --- tests written as values ---------------------------------------------

/// A test read from a [<Tests>] value: the labels from the value down to its
/// own, the expression that makes it, from its function's name on, and the
/// arguments after its label.
type private ValueCase =
    { Labels: string list
      Form: SynExpr
      Body: SynExpr list
      Kind: TestKind
      Status: TestStatus
      /// The helpers its enclosing lists bind between their tests.
      Helpers: SynBinding list }

let private label (e: SynExpr) =
    match stripTyped e with
    | SynExpr.Const (SynConst.String (text = t), _) -> Some t
    | _ -> None

/// The form an expression applies and its arguments, a pipe's function applied
/// to what it pipes.
let private applied (v: ValueTests) (e: SynExpr) =
    let head, args =
        match e with
        | Infix ("op_PipeLeft", f, a)
        | Infix ("op_PipeRight", a, f) ->
            let head, args = curried f
            head, args @ [ a ]
        | _ -> curried e
    match head with
    | SynExpr.Ident i -> Some i.idText
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ q; i ])) when q.idText = v.Module -> Some i.idText
    | _ -> None
    |> Option.bind v.Forms.TryFind
    |> Option.map (fun form -> form, args)

/// The statements of a sequence in order, and the bindings of the lets
/// among them. A stack of its own: a long list nests deep.
let private statements (e: SynExpr) =
    let found = ResizeArray<SynExpr> ()
    let lets = ResizeArray<SynBinding> ()
    let pending = Collections.Generic.Stack<SynExpr> [ e ]
    while pending.Count > 0 do
        match pending.Pop () with
        | SynExpr.Sequential (expr1 = a; expr2 = b) ->
            pending.Push b
            pending.Push a
        | SynExpr.LetOrUse ({ Bindings = bs; Body = body } as l) when not l.IsBang ->
            lets.AddRange bs
            pending.Push body
        | x -> found.Add x
    List.ofSeq found, List.ofSeq lets

/// A list or array literal's items, a yielded one as what it yields, and the
/// bindings of the lets among them.
let private items (e: SynExpr) =
    match stripTyped e with
    | SynExpr.ArrayOrListComputed (expr = x) -> Some (statements x)
    | SynExpr.ArrayOrList (exprs = xs) -> Some (xs, [])
    | _ -> None
    |> Option.map (fun (xs, lets) ->
        xs
        |> List.map (function
            | SynExpr.YieldOrReturn (flags = (true, _); expr = x) -> x
            | x -> x),
        lets)

/// The tests a [<Tests>] value's expression writes with literal labels, the
/// code around them that belongs to no test, and the named helpers its lists
/// bind between tests. A local named like a form is taken for a wrapper of it.
let private valueCases (v: ValueTests) (root: SynExpr) =
    let cases = ResizeArray<ValueCase> ()
    let rest = ResizeArray<SynExpr> ()
    let helpers = ResizeArray<SynBinding> ()
    let inheritStatus parent child =
        match parent with
        | TestStatus.Pending _ -> parent
        | TestStatus.Active -> child
    let rec read labels status scope (e: SynExpr) =
        LargeStack.guard ()
        let e = stripTyped e
        match applied v e with
        | Some (Sequenced, [ inner ]) -> read labels status scope inner
        | Some (Group p, [ name; list ]) when (label name).IsSome ->
            match items list with
            | Some (xs, lets) ->
                let own = lets |> List.filter isHelperBinding
                helpers.AddRange own
                for b in lets do
                    if not (isHelperBinding b) then rest.Add (bindingExpr b)
                xs |> List.iter (read ((label name).Value :: labels) (inheritStatus status p) (own @ scope))
            | None -> rest.Add e
        | Some (Case (at, kind, p), args) when args.Length > at + 1 && (label args[at]).IsSome ->
            cases.Add
                { Labels = List.rev ((label args[at]).Value :: labels)
                  Form = e
                  Body = List.skip (at + 1) args
                  Kind = kind
                  Status = inheritStatus status p
                  Helpers = scope }
        | _ -> rest.Add e
    read [] TestStatus.Active [] root
    List.ofSeq cases, List.ofSeq rest, List.ofSeq helpers

let private emptyBody (body: SynExpr list) =
    match body |> List.map stripTyped with
    | [ SynExpr.ComputationExpr (expr = e) ]
    | [ SynExpr.Lambda (parsedData = Some (_, e)) ] -> isUnit e
    | _ -> false

/// A test written as a value, as a unit of kind test inside the value, and its helpers.
let private caseUnits (ctx: Context) (v: ValueTests) container (c: ValueCase) : ParsedUnit list =
    let r = c.Form.Range
    let name = List.last c.Labels
    let helpers = c.Body |> List.collect helpersIn
    let helperRanges = helpers |> List.map _.RangeOfBindingWithRhs
    let ts = ownTokens ctx r helperRanges
    let body = ts |> List.filter (fun t -> c.Body |> List.exists (fun b -> inRange b.Range t))
    let ofKind kinds = textsOfKind kinds ts
    let locals = c.Body |> List.map boundNames |> Set.unionMany
    let text = rangeText ctx.Lines
    let roles = fieldRoles ctx body
    let self =
        { Name = name
          Kind = DefinitionKind.Test
          Container = container
          FieldOwner = ctx.Fields.Owner
          FieldReads = fieldReads roles
          FieldsDeclaredIn = Map.empty
          Span = sourceSpan r
          Helpers = helperRanges |> List.map (fun h -> (sourceSpan h).Lines)
          Params = 0
          Private = false
          Pinned = true
          Fixture = false
          Operators = ofKind [ Keyword; Operator ]
          Operands = ofKind [ Identifier; Literal; StringLiteral ]
          Decisions = c.Body |> List.collect decisions
          Flow = c.Body |> List.map (fun b -> match flowOf None (stripTyped b) with Deep f -> f | f -> f) |> Cognitive.sequence
          Lloc = 1 + (c.Body |> List.sumBy lloc)
          Tokens = normalize locals body
          BodyTokens = bodyTokens structure locals ctx.Labels ctx.NameUses roles body
          Forwards = false
          Spellings = Map.empty
          Term =
            match c.Body |> List.choose (termOf ctx locals [] helperRanges) with
            | [] -> None
            | terms -> Some (List.reduce Terms.merge terms)
          References = references locals body
          TestFacts =
            Some
                { Id = String.concat v.Joiner c.Labels
                  Attributes = []
                  Traits = []
                  Kind = c.Kind
                  Invocations = c.Body |> List.collect (testInvocations text c.Helpers)
                  Status = c.Status
                  TimeoutMs = None
                  Empty = emptyBody c.Body
                  Naming = if c.Labels.Length = 1 then MayPrefixAssembly else DeclaredId
                  Source = text r } }
    self :: (helpers |> List.collect (unitsOf ctx (container + "." + name) DefinitionKind.LocalFunction Visibility.Private))

/// Does a binding hold tests as a value: one without arguments [<Tests>] marks,
/// in a file that opens Expecto or Fuchu?
let private testsValue (ctx: Context) (b: SynBinding) =
    match ctx.ValueTests, b with
    | Some v, SynBinding (headPat = head) when not (hasArgs b) && attributeNames b |> List.contains "Tests" ->
        headName head |> Option.map (fun name -> v, name)
    | _ -> None

// --- values that hold code -----------------------------------------------

/// Does a value's expression hold code rather than data: a local, a branch, a
/// loop, statements in sequence, a lambda, a composition, or an object or
/// computation expression? A list holds what its items do.
let rec private holdsCode (e: SynExpr) =
    LargeStack.guard ()
    match e with
    | SynExpr.LetOrUse _
    | SynExpr.IfThenElse _
    | SynExpr.Match _
    | SynExpr.MatchBang _
    | SynExpr.TryWith _
    | SynExpr.TryFinally _
    | SynExpr.While _
    | SynExpr.WhileBang _
    | SynExpr.For _
    | SynExpr.ForEach _
    | SynExpr.Sequential _
    | SynExpr.Lambda _
    | SynExpr.DotLambda _
    | SynExpr.MatchLambda _
    | SynExpr.ObjExpr _
    | SynExpr.ComputationExpr _
    | Infix (("op_ComposeRight" | "op_ComposeLeft"), _, _) -> true
    | SynExpr.ArrayOrListComputed (expr = x) ->
        let items, lets = statements x
        not lets.IsEmpty || items |> List.exists holdsCode
    | _ -> children e |> List.exists holdsCode

/// What an expression and the helpers in it name that isn't local: names on
/// their own, and whether a test form or its like is named by its module.
let private outerNames (ctx: Context) (v: ValueTests) (e: SynExpr) =
    let names = Collections.Generic.HashSet<string> ()
    let mutable qualified = false
    let pending = Collections.Generic.Stack<SynExpr> [ e ]
    while pending.Count > 0 do
        let e = pending.Pop ()
        match e with
        | SynExpr.Ident i ->
            let at = startPosition i.idRange
            if not (ctx.Labels.Contains at) && (boundAt ctx.Binders i.idText at).IsNone then names.Add i.idText |> ignore
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) when ids.Length > 1 ->
            let last = ids[ids.Length - 1].idText
            let owner = ids[ids.Length - 2].idText
            if (owner = v.Module || owner = "Tests" || owner = "Test") && (v.Forms.ContainsKey last || v.Others.Contains last) then qualified <- true
        | SynExpr.LetOrUse { Bindings = bs } -> bs |> List.filter isHelperBinding |> List.iter (bindingExpr >> pending.Push)
        | _ -> ()
        children e |> List.iter pending.Push
    names, qualified

let private isTestName (ctx: Context) (v: ValueTests) name =
    ctx.TestNames.TryFind name |> Option.defaultWith (fun () -> v.Forms.ContainsKey name || v.Others.Contains name)

let private namesTests (ctx: Context) v e =
    let names, qualified = outerNames ctx v e
    qualified || names |> Seq.exists (isTestName ctx v)

/// Does a value make tests that aren't units: marked, or naming what makes them?
let private makesTests (ctx: Context) (b: SynBinding) =
    attributeNames b |> List.contains "Tests"
    || ctx.ValueTests |> Option.exists (fun v -> namesTests ctx v (bindingExpr b))

/// ctx where names make tests or don't.
let private naming makes names (ctx: Context) =
    match ctx.ValueTests with
    | Some v -> { ctx with TestNames = names |> Seq.filter (fun n -> isTestName ctx v n <> makes) |> Seq.fold (fun known n -> Map.add n makes known) ctx.TestNames }
    | None -> ctx

let private declaredNames (SynBinding (headPat = head) as b) =
    match headName head with
    | Some name when hasArgs b -> [ name ]
    | _ -> List.ofSeq (patternNames true head)

/// ctx after bindings that see each other: those make tests that name what
/// does, directly or through one another.
let private namingTogether (bs: SynBinding list) (ctx: Context) =
    match ctx.ValueTests with
    | None -> ctx
    | Some v ->
        let ctx = ctx |> naming false (bs |> Seq.collect declaredNames)
        let read = bs |> List.map (fun b -> b, outerNames ctx v (bindingExpr b))
        let users =
            read
            |> Seq.collect (fun (b, (names, _)) -> names |> Seq.map (fun n -> n, b))
            |> Seq.groupBy fst
            |> Seq.map (fun (n, uses) -> n, uses |> Seq.map snd |> List.ofSeq)
            |> dict
        let making = Collections.Generic.HashSet<string> ()
        let pending =
            read
            |> Seq.filter (fun (b, (names, qualified)) -> qualified || attributeNames b |> List.contains "Tests" || names |> Seq.exists (isTestName ctx v))
            |> Seq.map fst
            |> Collections.Generic.Stack
        while pending.Count > 0 do
            for name in declaredNames (pending.Pop ()) do
                if making.Add name then Dict.tryGetValue name users |> Option.iter (List.iter pending.Push)
        naming true making ctx

/// ctx in and after a let of a module or class.
let private declaring isRec (bs: SynBinding list) (ctx: Context) =
    match ctx.ValueTests with
    | None -> ctx, ctx
    | Some _ when isRec ->
        let after = namingTogether bs ctx
        after, after
    | Some _ -> ctx, bs |> List.fold (fun after b -> naming (makesTests ctx b) (declaredNames b) after) ctx

/// A binding without arguments as copy search reads it, if it holds code. Not
/// one whose tests are units already, nor a type's `do`.
let private codeValue (ctx: Context) container (b: SynBinding) =
    match b with
    | SynBinding (kind = SynBindingKind.Normal; headPat = head; expr = e) when holdsCode e ->
        let unit = unitOf ctx container (if makesTests ctx b then DefinitionKind.Test else DefinitionKind.Value) (visibilityOf b) b
        match headName head, List.ofSeq (patternNames true head) with
        | None, (_ :: _ as names) -> Some { unit with Name = String.concat ", " names }
        | _ -> Some unit
    | _ -> None

let private longName (ids: Ident list) = ids |> List.map _.idText |> String.concat "."

type private Collected =
    { Units: ParsedUnit list
      Values: ParsedUnit list
      Top: SynExpr list
      Namespaces: string list
      Imports: string list
      Declares: string list }

let private empty = { Units = []; Values = []; Top = []; Namespaces = []; Imports = []; Declares = [] }

let private (++) a b =
    { Units = a.Units @ b.Units
      Values = a.Values @ b.Values
      Top = a.Top @ b.Top
      Namespaces = a.Namespaces @ b.Namespaces
      Imports = a.Imports @ b.Imports
      Declares = a.Declares @ b.Declares }

/// Code outside any function, its helpers measured as units of their own,
/// contained in the value they belong to when it has a name.
let private topLevel ctx container (owned: (string option * SynExpr) list) =
    let inside name =
        match name with
        | Some n when container = "" -> n
        | Some n -> container + "." + n
        | None -> container
    { empty with
        Units = owned |> List.collect (fun (name, e) -> helpersIn e |> List.collect (unitsOf ctx (inside name) DefinitionKind.LocalFunction Visibility.Private))
        Top = owned |> List.map snd }

[<RequireQualifiedAccess>]
type private BindingScope = Class | Module

let private letBindings ctx container scope (bs: SynBinding list) =
    let functions, values = bs |> List.partition hasArgs
    let inside name = if container = "" then name else container + "." + name
    let read = values |> List.map (fun b -> b, if scope = BindingScope.Class then None else testsValue ctx b)
    let values = read |> List.filter (snd >> Option.isNone) |> List.map fst
    { empty with
        Units = functions |> List.collect (fun b -> unitsOf ctx container DefinitionKind.Function (if scope = BindingScope.Class then Visibility.Private else visibilityOf b) b)
        Values = values |> List.choose (codeValue ctx container) }
    ++ topLevel ctx container (values |> List.map (fun (SynBinding (headPat = head; expr = e)) -> headName head, e))
    ++ (read
        |> List.choose (fun (b, found) -> found |> Option.map (fun (v, name) -> b, v, name))
        |> List.map (fun (b, v, name) ->
            let cases, rest, helpers = valueCases v (bindingExpr b)
            { empty with
                Units =
                    (cases |> List.collect (caseUnits ctx v (inside name)))
                    @ (helpers |> List.collect (unitsOf ctx (inside name) DefinitionKind.LocalFunction Visibility.Private))
                Values = if cases.IsEmpty then Option.toList (codeValue ctx container b) else [] }
            ++ topLevel ctx container (rest |> List.map (fun e -> Some name, e)))
        |> List.fold (++) empty)

let private memberKind (SynBinding (headPat = head; valData = SynValData (memberFlags = flags)) as b) =
    match flags with
    | Some f when f.MemberKind = SynMemberKind.Constructor -> DefinitionKind.Constructor
    | _ when isProperty b && headName head = Some "Item" -> DefinitionKind.Indexer
    | _ when isProperty b -> DefinitionKind.Property
    | _ -> DefinitionKind.Method

let private memberUnits ctx container (b: SynBinding) =
    unitsOf ctx container (memberKind b) (visibilityOf b) b

let rec private members ctx container (ms: SynMemberDefn list) =
    let read ctx m =
        match m with
        | SynMemberDefn.Member (b, _) -> { empty with Units = memberUnits ctx container b }
        | SynMemberDefn.GetSetMember (get, set, r, _) ->
            let accessors = (Option.toList get @ Option.toList set) |> List.map (memberUnits ctx container)
            let property =
                match accessors |> List.map List.head with
                | [ g; s ] ->
                    [ { g with
                          Helpers = g.Helpers @ s.Helpers
                          Params = min g.Params s.Params
                          Private = g.Private && s.Private
                          Pinned = g.Pinned || s.Pinned
                          Operators = g.Operators @ s.Operators
                          Operands = g.Operands @ s.Operands
                          Decisions = g.Decisions @ s.Decisions
                          Flow = Cognitive.sequence [ g.Flow; s.Flow ]
                          Lloc = g.Lloc + s.Lloc - 1
                          Tokens = g.Tokens @ s.Tokens
                          BodyTokens = Array.append g.BodyTokens s.BodyTokens
                          Forwards = false
                          Spellings = Map.fold (fun m k v -> Map.add k v m) s.Spellings g.Spellings
                          Term = Terms.merge <!> g.Term <*> s.Term <|> g.Term <|> s.Term
                          References = g.References @ s.References } ]
                | units -> units
                |> List.map (fun u -> { u with Span = sourceSpan r })
            { empty with Units = property @ (accessors |> List.collect List.tail) }
        | SynMemberDefn.Interface (members = Some ms) ->
            let inner = members ctx container ms
            { inner with Units = inner.Units |> List.map (fun u -> { u with Pinned = true }) }
        | SynMemberDefn.AutoProperty (ident = ident; synExpr = e) -> topLevel ctx container [ Some ident.idText, e ]
        | _ -> empty
    ms
    |> List.mapFold
        (fun ctx m ->
            match m with
            | SynMemberDefn.LetBindings (bindings = bs; isRecursive = isRec) ->
                let within, after = declaring isRec bs ctx
                letBindings within container BindingScope.Class bs, after
            | _ -> read ctx m, ctx)
        ctx
    |> fst
    |> List.fold (++) empty

/// Constructor parameters and let values are reached by name, members and
/// record fields only through a self identifier. A let with arguments is a
/// function, and locals in initializers belong to those expressions.
let private fields owner (repr: SynTypeDefnRepr) (ms: SynMemberDefn list) : FieldScope =
    let property (SynBinding (headPat = head)) = headName head |> Option.toList
    let rec isFunction t =
        match t with
        | SynType.WithGlobalConstraints (typeName = inner) -> isFunction inner
        | t -> t.IsFun
    let bare =
        seq {
            for m in ms do
                match m with
                | SynMemberDefn.ImplicitCtor (ctorArgs = args) -> yield! patternNames true args
                | SynMemberDefn.LetBindings (bindings = bs) ->
                    for SynBinding (headPat = head) as b in bs do
                        if not (hasArgs b) then
                            match headName head with
                            | Some name -> yield name
                            | None -> yield! patternNames true head
                | _ -> ()
        }
    let qualified =
        seq {
            match repr with
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Record (recordFields = fs), _) ->
                for SynField (idOpt = id) in fs do yield! Option.toList id |> List.map _.idText
            | _ -> ()
            for m in ms do
                match m with
                | SynMemberDefn.AutoProperty (ident = i) -> yield i.idText
                | SynMemberDefn.AbstractSlot (slotSig = SynValSig (ident = SynIdent (i, _); synType = t)) when not (isFunction t) -> yield i.idText
                | SynMemberDefn.ValField (fieldInfo = SynField (idOpt = Some i)) -> yield i.idText
                // The parser calls a getter written as member x.P = ... a
                // Member. Its empty argument list distinguishes it from x.P().
                | SynMemberDefn.Member (SynBinding (headPat = (SynPat.LongIdent (argPats = SynArgPats.Pats []) as head)), _) ->
                    yield! headName head |> Option.toList
                | SynMemberDefn.GetSetMember (get, set, _, _) ->
                    for b in Option.toList get @ Option.toList set do yield! property b
                | _ -> ()
        }
    { Owner = owner; Bare = Set.ofSeq bare; Qualified = Set.ofSeq qualified }

let private typeDefn ctx container (SynTypeDefn (implicitConstructor = ctor; typeInfo = SynComponentInfo (attributes = attrs; longId = ids; typeParams = typars); typeRepr = repr; members = ms)) =
    let name = longName ids
    let inner = if container = "" then name else container + "." + name
    let arity = typars |> option (fun (t: SynTyparDecls) -> t.TyparDecls.Length) 0
    let ctx = { ctx with Types = ctx.Types @ [ (if arity > 0 then $"{name}`{arity}" else name) ]; TypeAttributes = ctx.TypeAttributes @ attributeUses (rangeText ctx.Lines) attrs }
    let reprMembers =
        match repr with
        | SynTypeDefnRepr.ObjectModel (members = rms) -> rms
        | _ -> []
    let all = reprMembers @ ms
    let own = fields (String.concat "." (ctx.Namespace :: ctx.Types)) repr (Option.toList ctor @ all)
    let own =
        Dictionary.tryGetValue own.Owner ctx.FieldsOf
        |> option (fun before -> { own with Qualified = own.Qualified + before.Qualified }) own
    ctx.FieldsOf[own.Owner] <- own
    let parameters =
        match ctor with
        | Some (SynMemberDefn.ImplicitCtor (ctorArgs = args)) -> List.ofSeq (patternNames true args)
        | _ -> []
    let ctx = { ctx with Fields = own } |> naming false parameters
    { members ctx inner all with Declares = [ name ] }

/// The names a type is made by: its own and its union cases'.
let private makerNames (SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr)) =
    match repr with
    | SynTypeDefnRepr.Simple (simpleRepr = SynTypeDefnSimpleRepr.Union (unionCases = cases)) -> (List.last ids).idText :: List.map caseName cases
    | _ -> [ (List.last ids).idText ]

let rec private decls ctx container isRec (ds: SynModuleDecl list) =
    // in a recursive module, each name is in scope from the start
    let start (ctx: Context) =
        if isRec then
            ctx
            |> naming false (ds |> Seq.collect (function SynModuleDecl.Types (typeDefns = ts) -> List.collect makerNames ts | _ -> []))
            |> namingTogether (ds |> List.collect (function SynModuleDecl.Let (bindings = bs) -> bs | _ -> []))
        else ctx
    let read (ctx: Context) d =
        match d with
        | SynModuleDecl.Types (defns, _) -> defns |> List.map (typeDefn ctx container) |> List.fold (++) empty
        | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (attributes = attrs; longId = ids); isRecursive = innerRec; decls = inner) ->
            let name = longName ids
            let full = if container = "" then name else container + "." + name
            decls { ctx with Types = ctx.Types @ [ name ]; TypeAttributes = ctx.TypeAttributes @ attributeUses (rangeText ctx.Lines) attrs } full innerRec inner ++ { empty with Declares = [ name ]; Namespaces = [ full ] }
        | SynModuleDecl.Expr (e, _) -> topLevel ctx container [ None, e ]
        | SynModuleDecl.Open (SynOpenDeclTarget.ModuleOrNamespace (SynLongIdent (id = ids), _), _) -> { empty with Imports = [ longName ids ] }
        | SynModuleDecl.NamespaceFragment m -> moduleOrNamespace ctx m
        | _ -> empty
    let isFramework (ids: Ident list) = [ expecto; fuchu ] |> List.exists (fun v -> v.Module = longName ids)
    let withForms (ctx: Context) =
        match ctx.ValueTests with
        | Some v -> { ctx with TestNames = ctx.TestNames |> Map.filter (fun n _ -> not (v.Forms.ContainsKey n || v.Others.Contains n)) }
        | None -> ctx
    ds
    |> List.mapFold
        (fun ctx d ->
            match d with
            | SynModuleDecl.Let (isRecursive = isLetRec; bindings = bs) ->
                let within, after = if isRec then ctx, ctx else declaring isLetRec bs ctx
                letBindings within container BindingScope.Module bs, after
            | SynModuleDecl.Types (typeDefns = ts) when not isRec ->
                let ctx = ctx |> naming false (ts |> Seq.collect makerNames)
                read ctx d, ctx
            | SynModuleDecl.Open (SynOpenDeclTarget.ModuleOrNamespace (SynLongIdent (id = ids), _), _) when isFramework ids ->
                read ctx d, start (withForms ctx)
            | _ -> read ctx d, ctx)
        (start ctx)
    |> fst
    |> List.fold (++) empty

and private moduleOrNamespace ctx (SynModuleOrNamespace (longId = ids; isRecursive = isRec; kind = kind; decls = ds; attribs = attrs)) =
    let full = longName ids
    let ctx =
        if kind.IsModule then { ctx with Namespace = longName (List.truncate (ids.Length - 1) ids); Types = [ (List.last ids).idText ]; TypeAttributes = attributeUses (rangeText ctx.Lines) attrs }
        else { ctx with Namespace = full; Types = []; Fields = FieldScope.empty; TypeAttributes = [] }
    let inner = decls ctx (if kind.IsModule then full else "") isRec ds
    let declared =
        if kind.IsModule then
            { empty with Declares = [ (List.last ids).idText ]; Namespaces = [ full; longName (List.truncate (ids.Length - 1) ids) ] }
        else { empty with Namespaces = [ full ] }
    inner ++ declared

// --- lint -----------------------------------------------------------------

let rec private appHead =
    function
    | SynExpr.App (funcExpr = f) -> appHead f
    | e -> e

/// A raise of a new exception (true), or a failwith or kin that can't carry an
/// inner exception (false). Raising a value already made is neither.
let private (|Throw|_|) (e: SynExpr) =
    let named name = function SynExpr.Ident i -> i.idText = name | _ -> false
    let failer = function SynExpr.Ident i -> failers.Contains i.idText | _ -> false
    let raised arg = match stripTyped arg with SynExpr.Ident _ | SynExpr.LongIdent _ -> None | _ -> Some true
    match e with
    | SynExpr.App (funcExpr = f; argExpr = arg) when named "raise" f -> raised arg
    | Infix ("op_PipeRight", arg, f)
    | Infix ("op_PipeLeft", f, arg) when named "raise" f -> raised arg
    | Infix ("op_PipeRight", _, f)
    | Infix ("op_PipeLeft", f, _) when failer f -> Some false
    | SynExpr.App _ when failer (appHead e) -> Some false
    | _ -> None

/// The throws e makes itself, with whether each can carry an inner exception;
/// not those in lambdas, local functions or nested handlers.
let rec private throwsIn (e: SynExpr) : (SynExpr * bool) list =
    match e with
    | Throw canCarry -> [ e, canCarry ]
    | SynExpr.Lambda _
    | SynExpr.MatchLambda _
    | SynExpr.ObjExpr _ -> []
    | SynExpr.TryWith (tryExpr = t) -> throwsIn t
    | SynExpr.LetOrUse { Bindings = bs; Body = body } ->
        (bs |> List.filter (isHelperBinding >> not) |> List.collect (bindingExpr >> throwsIn)) @ throwsIn body
    | _ -> childExprs e |> List.collect throwsIn

/// Does e hand on the value name whole: as itself, cast or parenthesised, as an
/// argument of an application or creation, an element of a tuple, array or
/// list, or a branch of an if? Its members (name.Message) don't count.
let rec private passesWhole name (e: SynExpr) =
    let any = List.exists (passesWhole name)
    match e with
    | SynExpr.Ident i -> i.idText = name
    | SynExpr.Paren (expr = x)
    | SynExpr.Typed (expr = x)
    | SynExpr.Upcast (expr = x)
    | SynExpr.Downcast (expr = x)
    | SynExpr.InferredUpcast (expr = x)
    | SynExpr.InferredDowncast (expr = x)
    | SynExpr.New (expr = x)
    | SynExpr.ArrayOrListComputed (expr = x) -> passesWhole name x
    | SynExpr.App (funcExpr = (SynExpr.App _ as f); argExpr = arg) -> any [ f; arg ]
    | SynExpr.App (argExpr = arg) -> passesWhole name arg
    | SynExpr.Tuple (exprs = xs)
    | SynExpr.ArrayOrList (exprs = xs) -> any xs
    | SynExpr.Sequential (expr1 = a; expr2 = b) -> any [ a; b ]
    | SynExpr.IfThenElse (thenExpr = t; elseExpr = f) -> any (t :: Option.toList f)
    | _ -> false

/// The throws in a handler that leave the caught exception out: a raise in any
/// handler, failwith and kin only where the handler names the exception.
let private droppingCaught (SynMatchClause (pat = p; resultExpr = result)) =
    let name = caughtName p
    throwsIn result
    |> List.filter (fun (t, canCarry) -> name |> option (fun n -> not (passesWhole n t)) canCarry)

/// The && and || in a condition, those in its lambdas left out.
let rec private logicalCount (e: SynExpr) =
    match e with
    | SynExpr.Lambda _
    | SynExpr.MatchLambda _ -> 0
    | Infix (op, l, r) when logicalOps.Contains op -> 1 + logicalCount l + logicalCount r
    | _ -> childExprs e |> List.sumBy logicalCount

let private keywords =
    set [ "let"; "rec"; "mutable"; "in"; "fun"; "function"; "match"; "with"; "if"; "then"; "else"; "elif"; "not"; "use"; "do"
          "yield"; "return"; "new"; "member"; "type"; "of"; "and"; "or"; "true"; "false"; "null"; "ignore"; "raise"; "failwith"
          "async"; "task"; "seq"; "for"; "to"; "downto"; "while"; "done"; "try"; "finally"; "open"; "module"; "private"
          "inline"; "when"; "printfn"; "sprintf" ]

let private codeLine =
    Text.RegularExpressions.Regex (@"^(?:(?:let|use|do)!?\s.*=.*|.*\|>.*|.* <- .*|match\s.*\bwith|if\s.*\bthen\b.*|\|\s.*->.*)$")

let private looksLikeCode = Lint.looksLikeCode codeLine keywords

/// The // comments alone on their lines (position, text after the
/// slashes), doc comments left out.
let private lineComments (lines: string array) (lexemes: Lexeme list) =
    lexemes
    |> List.filter (fun l -> l.Class = FSharpTokenCharKind.LineComment)
    |> List.groupBy _.Token.Line
    |> List.choose (fun (line, ls) ->
        let at = (ls |> List.minBy _.Token.Column).Token.Position
        let column = at.Column
        let text = lines[line - 1]
        let comment = text.Substring (column - 1)
        let doc = comment.StartsWith "///" && not (comment.StartsWith "////")
        if String.IsNullOrWhiteSpace (text.Substring (0, column - 1)) && comment.StartsWith "//" && not doc then
            Some (at, comment.TrimStart '/')
        else None)

let rec private parameterPattern pat =
    LargeStack.guard ()
    match pat with
    | SynPat.Paren (p, _)
    | SynPat.Attrib (pat = p) -> parameterPattern p
    | _ -> pat

let private interchangeable path patterns =
    let group pat =
        match parameterPattern pat with
        | SynPat.Tuple (isStruct = false; elementPats = ps) -> List.map parameterPattern ps
        | p -> [ p ]
    let primitive = function
        | SynPat.Typed (_, SynType.LongIdent (SynLongIdent (id = [ id ])), _) ->
            match id.idText with
            | "obj" | "unit" | "void" -> None
            | "int8" -> Some "sbyte"
            | "uint8" -> Some "byte"
            | "int32" -> Some "int"
            | "uint32" -> Some "uint"
            | "double" -> Some "float"
            | "single" -> Some "float32"
            | name when primitiveTypes.Contains name -> Some name
            | _ -> None
        | _ -> None
    patterns |> Seq.collect group |> Lint.interchangeable path primitive (fun p -> (sourceSpan p.Range).Start)

let private literal expr =
    match stripTyped expr with
    | SynExpr.Const (SynConst.String (text = text), _) -> Some (LiteralValue.Text text)
    | SynExpr.Const (SynConst.Int32 n, _) -> Some (LiteralValue.Integer n)
    | SynExpr.Const (SynConst.Char c, _) -> Some (LiteralValue.Character c)
    | _ -> None

let private sentinel subject fallback =
    let value = stripTyped fallback
    match stripTyped subject with
    | Path ids -> Lint.sentinel (sourceSpan value.Range).Start (Some (ids |> List.map _.idText)) (literal value)
    | _ -> None

let private (|OptionDefault|_|) = function
    | SynExpr.App (funcExpr = Path [ m; f ]; argExpr = fallback)
        when m.idText = "Option" && f.idText = "defaultValue" -> Some fallback
    | _ -> None

let private boundaryOperand expr =
    match stripTyped expr with
    | SynExpr.Const (SynConst.Int32 n, _) -> Some (BoundaryOperand.Number n)
    | SynExpr.Ident id -> Some (BoundaryOperand.Path [ id.idText ])
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = names)) ->
        Some (BoundaryOperand.Path (names |> List.map _.idText))
    | _ -> None

let private classify expr =
    let name e =
        match stripTyped e with
        | SynExpr.Ident id -> Some id.idText
        | _ -> None
    match expr with
    | Infix ("op_BooleanOr", l, r) -> Lint.Chain (Lint.Include, stripTyped l, stripTyped r)
    | Infix ("op_BooleanAnd", l, r) -> Lint.Chain (Lint.Exclude, stripTyped l, stripTyped r)
    | Infix ("op_Equality", l, r) -> Lint.comparison Lint.Include name literal l r
    | Infix ("op_Inequality", l, r) -> Lint.comparison Lint.Exclude name literal l r
    | _ -> Lint.Other

let private caseLabels clauses =
    seq {
        let pending = Collections.Generic.Stack<SynPat> ()
        for SynMatchClause (pat = p) in clauses do pending.Push p
        while pending.Count > 0 do
            match pending.Pop () with
            | SynPat.Paren (pat = p)
            | SynPat.As (lhsPat = p) -> pending.Push p
            | SynPat.Or (lhsPat = l; rhsPat = r) ->
                pending.Push l
                pending.Push r
            | SynPat.Wild _ -> ()
            | SynPat.Const (constant = SynConst.String (text = text)) -> yield Some (CaseLabel.Text text)
            | SynPat.LongIdent (longDotId = SynLongIdent (id = names)) when not names.IsEmpty ->
                yield Some (CaseLabel.Name (names |> List.map _.idText))
            | _ -> yield None
    }

let private lints path code nameUses units (nodes: obj seq) =
    // Nodes arrive parent first. A Set target can be a parenthesized path.
    let nonReads = Collections.Generic.HashSet<SynExpr> (HashIdentity.Reference)
    let memberAt = Lint.flagMember units
    let field ids =
        match List.rev ids with
        | (name: Ident) :: receiver -> memberAt (sourceSpan name.idRange).Start name.idText (Some (List.rev receiver |> List.map _.idText))
        | [] -> None
    let operand expr =
        match stripTyped expr with
        | SynExpr.App (funcExpr = SynExpr.Ident f; argExpr = arg) when f.idText = "not" -> stripTyped arg
        | e -> e
    let flag expr =
        match operand expr with
        | Path ids -> field ids
        | _ -> None
    let presence expr =
        match operand expr with
        | Path ids ->
            match List.rev ids with
            | test :: rest when test.idText = "IsSome" || test.idText = "IsNone" || test.idText = "HasValue" ->
                field (List.rev rest)
            | _ -> None
        | SynExpr.App (funcExpr = Path [ m; f ]; argExpr = arg)
            when m.idText = "Option" && (f.idText = "isSome" || f.idText = "isNone") ->
            match stripTyped arg with
            | Path ids -> field ids
            | _ -> None
        | _ -> None
    let optional (SynExprRecordField (fieldName = (SynLongIdent (id = names), _); expr = value)) =
        match Option.map stripTyped value, List.rev names with
        | Some (Path [ id ]), name :: _ when id.idText = "None" -> Some name.idText
        | Some (SynExpr.App (funcExpr = Path [ id ])), name :: _ when id.idText = "Some" -> Some name.idText
        | _ -> None
    let observe = Lint.classifications classify (fun e -> (sourceSpan e.Range).Start)
    let evidence = ResizeArray<_> ()
    let classifier (ids: Ident list) arg =
        let argument () =
            match stripTyped arg with
            | Path path -> Some (path |> List.map _.idText)
            | _ -> None
        match Lint.classifierCall (List.last ids).idText argument with
        | Some fact -> evidence.Add ((sourceSpan ids.Head.idRange).Start, fact)
        | None -> ()
    let predicate expr =
        let e = stripTyped expr
        match e with
        | Infix (op, _, _) when logicalOps.Contains op ->
            rangeTokens code e.Range |> Seq.map _.Text
            |> Lint.predicate (startPosition e.Range)
            |> Option.iter evidence.Add
        | _ -> ()
    let at rule (r: range) = Lint.finding path (startPosition r) rule
    let isBool =
        function
        | SynExpr.Const (SynConst.Bool _, _) -> true
        | _ -> false
    let isZero =
        function
        | SynExpr.Const (SynConst.Int32 0, _) -> true
        | _ -> false
    let isLength =
        function
        | SynExpr.App (funcExpr = SynExpr.LongIdent (longDotId = SynLongIdent (id = [ m; f ]))) ->
            f.idText = "length" && List.contains m.idText [ "List"; "Seq"; "Array" ]
        | _ -> false
    let single =
        function
        | SynExpr.ArrayOrListComputed (false, SynExpr.Sequential _, _) -> false
        | SynExpr.ArrayOrListComputed (false, _, _) -> true
        | SynExpr.ArrayOrList (false, [ _ ], _) -> true
        | _ -> false
    let swallows (SynMatchClause (pat = p; whenExpr = guard; resultExpr = result)) =
        guard.IsNone
        && (match p with SynPat.Wild _ -> true | _ -> false)
        && (match result with SynExpr.Const (SynConst.Unit, _) -> true | _ -> false)
    let complex (c: SynExpr) =
        predicate c
        match logicalCount c with
        | count when count >= Lint.conditionLimit -> [ Lint.complexCondition path (startPosition c.Range) count ]
        | _ -> []
    let findings =
        [ for o in nodes do
              match o with
              | :? SynBinding as SynBinding (headPat = head; expr = body) ->
                  predicate body
                  yield! interchangeable path (parametersOf head)
              | :? SynMemberDefn as SynMemberDefn.ImplicitCtor (ctorArgs = args) ->
                  yield! interchangeable path [ args ]
              | :? SynMatchClause as SynMatchClause (whenExpr = Some guard) -> yield! complex guard
              | :? SynExpr as x ->
                  match x with
                  | SynExpr.Match (clauses = clauses)
                  | SynExpr.MatchBang (clauses = clauses)
                  | SynExpr.MatchLambda (matchClauses = clauses) ->
                      Lint.discriminator (sourceSpan x.Range).Start (caseLabels clauses) |> Option.iter evidence.Add
                  | SynExpr.ArrayOrListComputed _ | SynExpr.ArrayOrList _ ->
                      match items x with
                      | Some (xs, []) -> Lint.collection (sourceSpan x.Range).Start (Seq.map literal xs) |> Option.iter evidence.Add
                      | _ -> ()
                  | SynExpr.Record (recordFields = fields) ->
                      evidence.AddRange (Lint.initializedPairs (sourceSpan x.Range).Start None (Seq.choose optional fields))
                  | Infix (op, l, r) when logicalOps.Contains op ->
                      Lint.presencePair (sourceSpan x.Range).Start presence l r |> Option.iter evidence.Add
                      evidence.AddRange (observe x)
                      Lint.booleanPair (sourceSpan x.Range).Start flag l r |> Option.iter evidence.Add
                  | SynExpr.Lambda (parsedData = Some (pats, _)) -> yield! interchangeable path pats
                  | SynExpr.IfThenElse (ifExpr = c)
                  | SynExpr.While (whileExpr = c)
                  | SynExpr.WhileBang (whileExpr = c) -> yield! complex c
                  | Infix (("op_Equality" | "op_Inequality"), l, r) when isBool l || isBool r -> yield at LintRule.BoolLiteralComparison x.Range
                  | Infix (("op_Equality" | "op_Inequality" | "op_GreaterThan"), l, r) when (isLength l && isZero r) || (isZero l && isLength r) ->
                      yield at LintRule.LengthForEmpty x.Range
                  | Infix ("op_Append", SynExpr.Ident _, r) when single r -> yield at LintRule.ListAppendSingle x.Range
                  | SynExpr.Set (targetExpr = target) -> nonReads.Add (stripTyped target) |> ignore
                  | NameOf nameUses named -> nonReads.Add named |> ignore
                  | Path (_ :: _ :: _ as ids) ->
                      let memberName = List.last ids
                      let receiver () =
                          if nonReads.Contains x || (nameUseAt nameUses memberName).IsSome then None
                          else Some (List.take (ids.Length - 1) ids |> List.map _.idText)
                      match Lint.storedClassification memberName.idText receiver with
                      | Some fact -> evidence.Add ((sourceSpan x.Range).Start, fact)
                      | None -> ()
                  | Infix (op, arg, Path ids) when op = pipeRight -> classifier ids arg
                  | Infix (op, subject, OptionDefault fallback) when op = pipeRight ->
                      sentinel subject fallback |> Option.iter evidence.Add
                  | Infix (op, l, r) ->
                      let compare = Lint.boundary SourceLanguage.FSharp boundaryOperand
                      let fact =
                          match op with
                          | "op_LessThan" -> compare Strict l r
                          | "op_LessThanOrEqual" -> compare Inclusive l r
                          | "op_GreaterThan" -> compare Strict r l
                          | "op_GreaterThanOrEqual" -> compare Inclusive r l
                          | _ -> None
                      fact |> Option.iter (fun f -> evidence.Add ((sourceSpan x.Range).Start, f))
                  // Both halves of an infix expression are applications in the syntax tree.
                  | SynExpr.App (funcExpr = SynExpr.App (isInfix = true)) -> ()
                  | SynExpr.App (isInfix = false; argExpr = arg)
                  | SynExpr.New (expr = arg) ->
                      match x with
                      | SynExpr.App (funcExpr = SynExpr.App (funcExpr = SynExpr.Ident f; argExpr = subject)) when f.idText = "defaultArg" ->
                          sentinel subject arg |> Option.iter evidence.Add
                      | SynExpr.App (funcExpr = Path ids) -> classifier ids arg
                      | SynExpr.App (funcExpr = OptionDefault fallback) ->
                          sentinel arg fallback |> Option.iter evidence.Add
                      | _ -> ()
                      let items =
                          match arg with
                          | SynExpr.Paren (expr = SynExpr.Tuple (isStruct = false; exprs = xs)) -> xs
                          | _ -> [ arg ]
                      for item in items do
                          let value = withoutParens item
                          if isBool value then yield at LintRule.PositionalBoolean value.Range
                  | SynExpr.TryWith (withCases = cs) ->
                      if cs |> List.exists swallows then yield at LintRule.EmptyCatch x.Range
                      for t, canCarry in cs |> List.collect droppingCaught do
                          let f = at LintRule.ThrowWithoutInner t.Range
                          yield if canCarry then f else { f with Message = "failwith can't carry the caught exception: raise one built with it as the inner exception" }
                  | _ -> ()
              | _ -> () ]
    List.distinct findings, List.distinct (List.ofSeq evidence)

// --- the file -------------------------------------------------------------

/// The file at path; marks are the attributes that make a function a test, and
/// resolved what its project's type check settled.
let parse (marks: Set<string>) (resolved: Resolved) (path: string) (source: string) : ParsedFile =
    let tree = parseTree path source
    let lines = source.Replace("\r\n", "\n").Split '\n'
    let lines = if lines.Length > 0 && lines[lines.Length - 1] = "" then lines[.. lines.Length - 2] else lines
    let lexemes = lex path lines
    let code = lexemes |> List.filter isCode |> List.map _.Token
    let lineStarts = Array.append [| 0 |] [| for i in 0 .. source.Length - 1 do if source[i] = '\n' then i + 1 |]
    let labels = labelsIn resolved tree
    let binders = bindersIn tree
    let nameUses = nameUsesIn (fun i -> (boundAt binders i.idText (startPosition i.idRange)).IsSome) labels tree
    let ctx = { Path = path; Code = Array.ofList code; Lines = lines; LineStarts = lineStarts; Namespace = ""; Marks = marks; Types = []; Labels = labels; NameUses = nameUses; Binders = binders; Known = knownIn tree; TypeSpans = Spans (typesIn tree |> List.map (fun t -> t.Range, ())); FieldsOf = Collections.Generic.Dictionary (); Fields = FieldScope.empty; TypeAttributes = []; ValueTests = valueTestsIn tree; TestNames = Map.empty }
    let collected =
        match tree with
        | ParsedInput.ImplFile file -> file.Contents |> List.map (moduleOrNamespace ctx) |> List.fold (++) empty
        | ParsedInput.SigFile _ -> empty
    let classes =
        lineClasses lines.Length (lexemes |> List.filter isCode |> List.map _.Token.Line) (lexemes |> List.filter isComment |> List.map _.Token.Line)
    let comments =
        lexemes
        |> List.filter isComment
        |> List.groupBy _.Token.Line
        |> List.map (fun (line, ls) ->
            let first = ls |> List.minBy _.Token.Column
            first.Token.Position, lines[line - 1].Substring (first.Token.Column - 1))
    let extents =
        let fromUnits = collected.Units |> List.map _.Span.Lines
        let fromTop = collected.Top |> List.map (fun e -> (sourceSpan e.Range).Lines)
        fromUnits @ fromTop
    let findings, evidence = lints path ctx.Code ctx.NameUses collected.Units (everything (fun _ -> true) tree)
    { Namespaces = collected.Namespaces |> List.filter ((<>) "") |> List.distinct
      Imports = collected.Imports |> List.distinct
      Declares = collected.Declares |> List.distinct
      Mentions = mentions code
      TopDecisions = collected.Top |> List.collect decisions
      TopFlow = collected.Top |> List.map (flowOf None) |> Cognitive.sequence
      Units = collected.Units
      Values = collected.Values
      Tokens = normalize (boundNames tree) code
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Evidence = evidence
      Lints = findings @ Lint.commentedOutCode path looksLikeCode (lineComments lines lexemes) }

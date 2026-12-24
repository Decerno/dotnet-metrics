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
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization
open DotnetMetrics.Syntax

// --- reading --------------------------------------------------------------

let private checker = lazy (FSharpChecker.Create ())

// as an application's last file, so one with no module declaration parses
let private strict = { FSharpParsingOptions.Default with IsExe = true }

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

let private worthReadingType = ConcurrentDictionary<Type, bool> ()

let private worthReading (o: obj) =
    not (isNull o)
    && worthReadingType.GetOrAdd (o.GetType (), Func<Type, bool> (fun t ->
        not (skipped |> List.exists (fun s -> s.IsAssignableFrom t))
        && (generic t || FSharpType.IsTuple t || (t.Namespace = syntaxNamespace))))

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

let private hasArgs (SynBinding (headPat = head; expr = e)) =
    match head with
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

let private attributeNames (SynBinding (attributes = attrs)) =
    attrs |> List.collect _.Attributes |> List.map (fun a -> attributeName (a.TypeName.LongIdent |> List.map _.idText |> String.concat "."))

let private isPrivateBinding (SynBinding (accessibility = access; headPat = head)) =
    let patternAccess =
        match head with
        | SynPat.LongIdent (accessibility = a)
        | SynPat.Named (accessibility = a) -> a
        | _ -> None
    match access <|> patternAccess with
    | Some (SynAccess.Private _) -> true
    | _ -> false

let private overrides (SynBinding (valData = SynValData (memberFlags = flags))) =
    match flags with
    | Some f -> f.IsOverrideOrExplicitImpl
    | None -> false

let private isProperty (SynBinding (valData = SynValData (memberFlags = flags))) =
    match flags with
    | Some f -> f.MemberKind <> SynMemberKind.Member && f.MemberKind <> SynMemberKind.Constructor && f.MemberKind <> SynMemberKind.ClassConstructor
    | None -> false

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
    | SynExpr.LetOrUse (bindings = bs; body = body) ->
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
        | SynExpr.LetOrUse (bindings = bs) -> bs |> List.filter (isHelperBinding >> not) |> List.length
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
        | SynExpr.LetOrUse (bindings = bs) -> bs |> List.filter isHelperBinding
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

/// Every name a pattern under o binds, as locals.
let private boundNames (o: obj) = everything (fun _ -> true) o |> Seq.choose boundName |> Set.ofSeq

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

/// The functions and union cases every F# file sees: those of FSharp.Core's
/// [<AutoOpen>] modules and of the namespaces it opens itself.
let private fsharpCore =
    lazy
        (let core = typeof<option<int>>.Assembly
         let opened = core.GetCustomAttributes<AutoOpenAttribute> () |> Seq.map _.Path |> Set.ofSeq
         let isModule (t: Type) =
             t.GetCustomAttributes<CompilationMappingAttribute> () |> Seq.exists (fun a -> a.SourceConstructFlags = SourceConstructFlags.Module)
         let rec path (t: Type) = if isNull t.DeclaringType then t.FullName else path t.DeclaringType + "." + t.Name
         let rec isOpen (t: Type) =
             opened.Contains (path t)
             || t.IsDefined (typeof<AutoOpenAttribute>, false)
                && (if isNull t.DeclaringType then opened.Contains t.Namespace else isOpen t.DeclaringType)
         let sourceName (m: MemberInfo) =
             match Option.ofObj (m.GetCustomAttribute<CompilationSourceNameAttribute> ()) with
             | Some a -> a.SourceName
             | None -> m.Name
         let types = core.GetExportedTypes ()
         let functions =
             types
             |> Seq.filter (fun t -> isModule t && isOpen t)
             |> Seq.collect (fun m -> m.GetMembers (BindingFlags.Public ||| BindingFlags.Static))
             |> Seq.filter (fun m -> m :? MethodInfo || m :? PropertyInfo)
             |> Seq.map (fun m -> sourceName m, Function)
         // A list's cases are [] and ::, not the Empty and Cons they compile to.
         let cases =
             types
             |> Seq.filter (fun t -> opened.Contains t.Namespace && isNull t.DeclaringType && FSharpType.IsUnion t && t <> typedefof<list<_>>)
             |> Seq.collect FSharpType.GetUnionCases
             |> Seq.map (fun c -> c.Name, UnionCase (c.GetFields () |> Array.map _.Name |> Set.ofArray))
         Seq.append functions cases |> Map.ofSeq)

/// A class's constructor parameters and settable properties, across its
/// augmentations, and whether it inherits members not read here.
type private ClassNames = { Names: Set<string>; Constructible: bool; Inherits: bool }

/// What a module-level declaration of the file is.
type private Declaration =
    | DeclaredFunction
    | DeclaredCase of fields: Set<string>
    /// Its names are in Declared.Classes under this name, augmentations included.
    | DeclaredClass of name: string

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

/// The functions, union and exception cases and types declared at module level
/// under ds, each under its path from the file's top, innermost first. A union
/// case is under its type and, as it is in scope without it, under its module.
let rec private qualifiedIn (enclosing: string list) (ds: SynModuleDecl list) : (string list * Declaration) seq =
    seq {
        LargeStack.guard ()
        for d in ds do
            match d with
            | SynModuleDecl.Let (bindings = bs) ->
                for SynBinding (headPat = head) in bs do
                    match head with
                    | SynPat.LongIdent (longDotId = SynLongIdent (id = [ name ]))
                    | SynPat.Named (ident = SynIdent (name, _)) -> yield name.idText :: enclosing, DeclaredFunction
                    | _ -> ()
            | SynModuleDecl.Types (typeDefns = ts) ->
                for SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr) in ts do
                    let name = (List.last ids).idText
                    yield name :: enclosing, DeclaredClass name
                    match repr with
                    | SynTypeDefnRepr.Simple (simpleRepr = SynTypeDefnSimpleRepr.Union (unionCases = cases)) ->
                        for c in cases do
                            yield caseName c :: name :: enclosing, DeclaredCase (caseFields c)
                            yield caseName c :: enclosing, DeclaredCase (caseFields c)
                    | _ -> ()
            | SynModuleDecl.Exception (exnDefn = SynExceptionDefn (exnRepr = SynExceptionDefnRepr (caseName = c))) ->
                yield caseName c :: enclosing, DeclaredCase (caseFields c)
            | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (longId = ids); decls = inner) -> yield! qualifiedIn (reversedNames ids @ enclosing) inner
            | SynModuleDecl.NamespaceFragment (SynModuleOrNamespace (longId = ids; decls = inner)) -> yield! qualifiedIn (reversedNames ids) inner
            | _ -> ()
    }

let private qualifiedDeclarations (tree: ParsedInput) =
    match tree with
    | ParsedInput.ImplFile file -> file.Contents |> Seq.collect (fun (SynModuleOrNamespace (longId = ids; decls = ds)) -> qualifiedIn (reversedNames ids) ds) |> List.ofSeq
    | ParsedInput.SigFile _ -> []

/// Adds what o declares to d: a value (any name bound anywhere, scopes aside),
/// a union or exception case, or a class.
let private declare (d: Declared) (o: obj) =
    boundName o |> Option.iter (d.Values.Add >> ignore)
    match o with
    | :? SynBinding as b ->
        match b, memberKindOf b with
        | SynBinding (headPat = SynPat.LongIdent (longDotId = SynLongIdent (id = [ name ]))), None -> d.Values.Add name.idText |> ignore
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

/// The file's module-level declarations whose path ends with a qualified
/// name, given innermost first.
let private declaredAt (d: Declared) (reversed: string list) =
    match d.Qualified.TryGetValue (List.head reversed) with
    | true, named -> named |> List.filter (fun (path, _) -> List.length path >= reversed.Length && List.truncate reversed.Length path = reversed) |> List.map snd
    | _ -> []

let private declaredClass (d: Declared) found =
    found |> List.tryPick (function DeclaredClass name -> Some (classCallee d name) | _ -> None)

/// What a qualified name refers to among the file's declarations whose path
/// ends with it, by the same precedence as calleeNamed's, else by its case.
let private qualifiedCallee (d: Declared) (reversed: string list) =
    let found = declaredAt d reversed
    found
    |> List.tryPick (function DeclaredCase fields -> Some (UnionCase fields) | _ -> None)
    |> Option.orElse (if List.contains DeclaredFunction found then Some Function else None)
    |> Option.orElse (declaredClass d found)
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
          Qualified = qualifiedDeclarations tree |> List.groupBy (fst >> List.head) |> readOnlyDict }
    let at (i: Ident) = i.idRange.StartLine, i.idRange.StartColumn + 1
    let fields = Collections.Generic.HashSet<int * int> ()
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

/// The types C# and VB name by keyword, which stay as written there.
let private primitiveTypes =
    set [ "bool"; "byte"; "sbyte"; "char"; "decimal"; "double"; "float"; "float32"; "single"; "int"; "int8"; "uint8"; "int16"; "uint16"
          "int32"; "uint32"; "uint"; "int64"; "uint64"; "nativeint"; "unativeint"; "obj"; "string"; "unit"; "void" ]

/// What the names that say something other than a value say: labelsIn's
/// label; an application's function is a call; a type is a type name, and
/// the namespaces and containing types before it labels. An application of a
/// type the file declares, as Fish(...), constructs it, and xs[0] indexes.
let private nameUsesIn (resolved: Resolved) (tree: ParsedInput) =
    let uses = NameUses ()
    for line, column in labelsIn resolved tree do addUse uses line column NameUse.Label
    let mark said (i: Ident) = addUse uses i.idRange.StartLine (i.idRange.StartColumn + 1) said
    let typeName (SynLongIdent (id = ids)) =
        ids |> List.iteri (fun k i ->
            mark (if k = ids.Length - 1 && not (primitiveTypes.Contains i.idText) then NameUse.TypeName else NameUse.Label) i)
    // the traversal skips types: each is read where it stands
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
        | SynType.Fun (argType = a; returnType = r) ->
            markType a
            markType r
        | SynType.Array (elementType = t)
        | SynType.Paren (innerType = t)
        | SynType.HashConstraint (innerType = t)
        | SynType.WithGlobalConstraints (typeName = t) -> markType t
        | _ -> ()
    let declared = Collections.Generic.HashSet<string> ()
    let applied = ResizeArray<Ident> ()
    let rec call f =
        match f with
        | SynExpr.Ident i -> applied.Add i
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids))
        | SynExpr.DotGet (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> applied.Add (List.last ids)
        | SynExpr.TypeApp (expr = inner) -> call inner
        | _ -> ()
    for o in everything (fun _ -> true) tree do
        match o with
        | :? SynTypeDefn as t ->
            let (SynTypeDefn (typeInfo = SynComponentInfo (longId = ids))) = t
            if not ids.IsEmpty then declared.Add (List.last ids).idText |> ignore
        | :? SynBindingReturnInfo as r ->
            let (SynBindingReturnInfo (typeName = t)) = r
            markType t
        | :? SynSimplePat as p ->
            match p with
            | SynSimplePat.Typed (targetType = t) -> markType t
            | _ -> ()
        | :? SynPat as p ->
            match p with
            | SynPat.Typed (targetType = t)
            | SynPat.IsInst (pat = t) -> markType t
            | _ -> ()
        | :? SynExpr as e ->
            match e with
            | SynExpr.Typed (targetType = t)
            | SynExpr.Upcast (targetType = t)
            | SynExpr.Downcast (targetType = t)
            | SynExpr.TypeTest (targetType = t)
            | SynExpr.ObjExpr (objType = t)
            | SynExpr.New (targetType = t) -> markType t
            | SynExpr.TypeApp (typeArgs = args) -> List.iter markType args
            | SynExpr.App (flag = ExprAtomicFlag.Atomic; isInfix = false; argExpr = SynExpr.ArrayOrListComputed _) -> ()
            | SynExpr.App (isInfix = false; funcExpr = f) -> call f
            | _ -> ()
        | _ -> ()
    for i in applied do
        if declared.Contains i.idText then mark NameUse.TypeName i
        elif not (compileTime.Contains i.idText) then mark NameUse.Call i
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

/// A token of a body, a name spelled one way whether in double backticks or not.
let private unescaped (t: Token) =
    if t.Kind = Identifier && t.Text.Length > 4 && t.Text.StartsWith "``" && t.Text.EndsWith "``" then { t with Text = t.Text[2 .. t.Text.Length - 3] } else t

let private inRange (r: range) (t: Token) =
    (t.Line > r.StartLine || t.Line = r.StartLine && t.Column - 1 >= r.StartColumn)
    && (t.Line < r.EndLine || t.Line = r.EndLine && t.Column - 1 < r.EndColumn)

/// The tokens of code, in order by line, that are in r and pass keep.
let private tokensIn (code: Token array) (r: range) keep =
    let mutable lo = 0
    let mutable hi = code.Length
    while lo < hi do
        let mid = (lo + hi) / 2
        if code[mid].Line < r.StartLine then lo <- mid + 1 else hi <- mid
    [ let mutable i = lo
      while i < code.Length && code[i].Line <= r.EndLine do
          let t = code[i]
          if inRange r t && keep t then yield t
          i <- i + 1 ]

// --- units ----------------------------------------------------------------

/// What an Expecto or Fuchu function makes of a test written as a value.
type private Form =
    /// A test, which argument is its label, whether FsCheck checks what it
    /// returns, and whether it is pending.
    | Case of label: int * property: bool * pending: bool
    /// A testList, and whether it is pending.
    | Group of pending: bool
    /// testSequenced: what it wraps keeps its name.
    | Sequenced

/// A test framework that writes tests as values: the module its functions
/// sit in, the text its runner joins labels with, and its forms by name.
type private ValueTests = { Module: string; Joiner: string; Forms: Map<string, Form> }

let private expecto =
    let cases =
        [ "test", 0, false; "testAsync", 0, false; "testTask", 0, false
          "testCase", 0, false; "testCaseAsync", 0, false; "testCaseTask", 0, false
          "testProperty", 0, true; "testPropertyWithConfig", 1, true; "testPropertyWithConfigs", 2, true ]
    { Module = "Expecto"
      Joiner = "."
      Forms =
        Map.ofList
            [ for name, label, property in cases do
                  yield name, Case (label, property, false)
                  yield "f" + name, Case (label, property, false)
                  yield "p" + name, Case (label, property, true)
              yield "testList", Group false
              yield "ftestList", Group false
              yield "ptestList", Group true
              yield "testSequenced", Sequenced ] }

let private fuchu =
    { Module = "Fuchu"
      Joiner = "/"
      Forms =
        Map.ofList
            [ "test", Case (0, false, false)
              "testCase", Case (0, false, false)
              "testProperty", Case (0, true, false)
              "testPropertyWithConfig", Case (1, true, false)
              "testList", Group false ] }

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
      /// What the file's names that are not values say.
      NameUses: NameUses
      Fields: FieldScope
      /// The locals of the definitions around a local function.
      Captured: Set<string>
      /// The attributes on those modules and types.
      TypeAttributes: AttributeUse list
      /// The framework [<Tests>] values hold tests of, if the file opens one.
      ValueTests: ValueTests option }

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
                            Start = r.StartLine, r.StartColumn + 1
                            End = r.EndLine, r.EndColumn + 1 }
                  | None -> () ]
            @ (others |> List.collect (invocations text))
        | SynExpr.Paren (expr = inner) when outer.IsSome -> within outer inner
        | SynExpr.DoBang (expr = awaited; range = r)
        | SynExpr.YieldOrReturnFrom (expr = awaited; range = r) -> within (Some r) awaited
        | SynExpr.LetOrUse (isBang = true; bindings = b :: ands; body = body; trivia = t) ->
            let awaited = bindingExpr b
            within (Some (Range.unionRanges t.LetOrUseKeyword awaited.Range)) awaited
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

let private caseOf (o: obj) =
    let read =
        caseReaders.GetOrAdd (o.GetType (), Func<Type, obj -> CaseInfo> (fun t ->
            if FSharpType.IsUnion (t, true) then
                let tag = FSharpValue.PreComputeUnionTagReader (t, true)
                let cases =
                    FSharpType.GetUnionCases (t, true)
                    |> Array.map (fun c ->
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
        | SynExpr.LetOrUse (isBang = true) -> true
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
    | SynExpr.LetOrUse (isBang = false; isUse = false; bindings = [ _ ]) -> true
    | _ -> false

let private identifiers = Text.RegularExpressions.Regex (@"[\w']+", Text.RegularExpressions.RegexOptions.Compiled)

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

/// A definition's body as a term: parentheses and pipes seen through, locals
/// as locals, a lambda as written rather than as the compiler desugars it.
let private termOf (ctx: Context) (locals: Set<string>) (helpers: range list) (body: SynExpr) =
    let b = Terms.Builder ()
    let offset (p: pos) =
        let line = p.Line - 1
        if line < 0 || line >= ctx.LineStarts.Length then 0 else ctx.LineStarts[line] + p.Column
    let spanOf (r: range) = offset r.Start, max 0 (offset r.End - offset r.Start)
    let leaf text (r: range) flags =
        let start, length = spanOf r
        let node = b.Add (start, length)
        b.Finish (node, Terms.label text, 0, flags)
    let isHelper (o: obj) =
        match o with
        | :? SynBinding as h -> helpers |> List.exists (fun r -> Range.equals r h.RangeOfBindingWithRhs)
        | _ -> false
    // names helpers use: the term leaves them out, so a local they capture
    // would look unused
    let captured =
        helpers
        |> Seq.collect (fun r -> identifiers.Matches (rangeText ctx.Lines r))
        |> Seq.map (fun m -> Terms.label (Terms.localText m.Value))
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
            b.Span (node, start, offset binding.RangeOfBindingWithRhs.End - start)
            b.Mark (node, TermFlags.Declares)
            for struct (i, _, _, _) in names do b.Mark (i, TermFlags.Outlives)
    // whether the next node's statements are a list's or array's elements
    let mutable listed = false
    // returns whether the subtree holds what only a computation expression may
    let rec build (hole: bool) (o: obj) : bool =
        LargeStack.guard ()
        let elements = listed
        listed <- false
        let holeFlag = if hole then TermFlags.Hole else TermFlags.None
        match o with
        | :? SynExpr as e ->
            match e with
            | SynExpr.Paren (expr = inner) -> buildAt hole e.Range inner
            | SynExpr.Ident ident when locals.Contains ident.idText ->
                leaf (Terms.localText ident.idText) e.Range (TermFlags.Local ||| holeFlag)
                false
            | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = [ target ]); expr = value) when locals.Contains target.idText ->
                // the local written to is no hole: a method pulled out can't assign the caller's
                let start, length = spanOf e.Range
                let node = b.Add (start, length)
                leaf (Terms.localText target.idText) target.idRange TermFlags.Local
                let inCe = build true value
                b.Finish (node, Terms.label (string Terms.MadeUp.LocalSet), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = first :: rest); expr = value) when locals.Contains first.idText && not rest.IsEmpty ->
                let start, length = spanOf e.Range
                let node = b.Add (start, length)
                leaf (Terms.localText first.idText) first.idRange (TermFlags.Local ||| TermFlags.Hole)
                let inCe = build true value
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.DotSet (rest |> List.map _.idText |> String.concat ".")), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.LongIdent (longDotId = SynLongIdent (id = first :: rest)) when locals.Contains first.idText && not rest.IsEmpty ->
                let start, length = spanOf e.Range
                let node = b.Add (start, length)
                leaf (Terms.localText first.idText) first.idRange (TermFlags.Local ||| TermFlags.Hole)
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.DotGet (rest |> List.map _.idText |> String.concat ".")), 1, holeFlag ||| (if hole then TermFlags.Root else TermFlags.None))
                false
            | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (isInfix = true; funcExpr = (SynExpr.Ident _ | SynExpr.LongIdent _ as op); argExpr = x); argExpr = f) when isPipe op ->
                let start, length = spanOf e.Range
                let node = b.Add (start, length)
                let j1 = build false f
                let j2 = build true x
                let inCe = j1 || j2
                b.Finish (node, Terms.label (nameof SynExpr.App), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | SynExpr.App (isInfix = false; funcExpr = SynExpr.App (isInfix = true; funcExpr = (SynExpr.Ident _ | SynExpr.LongIdent _ as op); argExpr = x); argExpr = y) ->
                // an operator and its operands as one node, as C# has them
                let start, length = spanOf e.Range
                let node = b.Add (start, length)
                let left = build true x
                let right = build true y
                let inCe = left || right
                b.Finish (node, Terms.label (Terms.madeUp Terms.MadeUp.Infix (operatorName op)), 2, holeFlag ||| (if hole && not inCe then TermFlags.Root else TermFlags.None))
                inCe
            | _ -> structural elements hole (Some e.Range) o
        | :? SynPat as p ->
            match p with
            | SynPat.Named (ident = SynIdent (ident, _)) ->
                leaf (Terms.localText ident.idText) p.Range (TermFlags.Local ||| TermFlags.Binder)
                false
            | SynPat.LongIdent (longDotId = SynLongIdent (id = [ ident ]); argPats = SynArgPats.Pats []) when Char.IsLower ident.idText[0] ->
                leaf (Terms.localText ident.idText) p.Range (TermFlags.Local ||| TermFlags.Binder)
                false
            | SynPat.Paren (pat = inner) -> build false inner
            | _ -> structural false false (Some p.Range) o
        | _ -> structural false false None o
    and buildAt hole (r: range) (inner: SynExpr) =
        match inner with
        | SynExpr.Paren (expr = deeper) -> buildAt hole r deeper
        | _ -> build hole inner
    and structural elements hole (r: range option) (o: obj) =
        let start, length = r |> Option.map spanOf |> Option.defaultValue (0, 0)
        let node = b.Add (start, length)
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
                leaf (string Terms.MadeUp.Helper) h.RangeOfBindingWithRhs TermFlags.None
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
                        listed <- info.Case = nameof SynExpr.ArrayOrListComputed || (elements && chain)
                        let c = build childHole v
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
        let root = (o :? SynExpr) && hole && not inCe
        let sequence = if chain && not elements then TermFlags.Sequence else TermFlags.None
        let scope = if scopes.Contains info.Case then TermFlags.Scope else TermFlags.None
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
        let top = b.Add (0, 0)
        build true body |> ignore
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

/// The blocks of e that copy at least two members, F#'s a; b; c chained as
/// nested sequentials, and e itself a block of one. A statement copies by
/// assignment, and through the record expressions and the applications with
/// named arguments that build a type, new Fish(Size = s.Size) or Fish(...)
/// where the file declares Fish, in it: elsewhere F# writes named arguments
/// and comparisons alike. Only fields are reached by a bare name; selves are
/// the identifiers that name the current instance.
let private copyBlocks (uses: NameUses) (fields: Set<string>) (locals: Set<string>) (selves: Set<string>) (e: SynExpr) =
    let constructs (i: Ident) =
        match uses.TryGetValue (struct (i.idRange.StartLine, i.idRange.StartColumn + 1)) with
        | true, NameUse.TypeName -> true
        | _ -> false
    let typeName t =
        match t with
        | SynType.LongIdent (SynLongIdent (id = ids))
        | SynType.App (typeName = SynType.LongIdent (SynLongIdent (id = ids))) when not ids.IsEmpty -> (List.last ids).idText
        | _ -> "object"
    let isSelf (i: Ident) = i.idText = "base" || selves.Contains i.idText
    /// The names e strings together with dots, parentheses aside.
    let rec path e =
        LargeStack.guard ()
        match e with
        | SynExpr.Ident i -> [ i ]
        | SynExpr.LongIdent (longDotId = SynLongIdent (id = ids)) -> ids
        | SynExpr.Paren (expr = inner) -> path inner
        | SynExpr.DotGet (expr = inner; longDotId = SynLongIdent (id = ids)) ->
            match path inner with
            | [] -> []
            | before -> before @ ids
        | _ -> []
    /// The receiver a path starts at, and the names after it. A field reached
    /// through self is one, unless a local has its name.
    let split (ids: Ident list) =
        match ids with
        | self :: field :: (_ :: _ as rest) when isSelf self && not (locals.Contains field.idText) -> Some (Named field.idText, rest)
        | self :: rest when isSelf self -> Some (Self, rest)
        | first :: rest -> Some (Named first.idText, rest)
        | [] -> None
    let memberOf (ids: Ident list) =
        match ids with
        | [ name ] when fields.Contains name.idText && not (locals.Contains name.idText) -> Some (Self, name.idText)
        | _ ->
            match split ids with
            | Some (receiver, [ name ]) -> Some (receiver, name.idText)
            | _ -> None
    let sourceOf value = memberOf (path value)
    let copy target (name: Ident) source =
        match source with
        | Some (from, other) when name.idText = other && from <> target -> [ { Source = from; Target = target; Member = name.idText } ]
        | _ -> []
    let created typeName (r: range) = Created (typeName, r.StartLine, r.StartColumn + 1)
    let ownerOf ids = split ids |> Option.map fst |> Option.toList
    /// The receiver that holds what e names.
    let rec objectOf e =
        LargeStack.guard ()
        match e, path e with
        | _, [ self; field ] when isSelf self && not (locals.Contains field.idText) -> [ Named field.idText ]
        | _, (_ :: _ as ids) -> ownerOf ids
        | SynExpr.DotGet (expr = inner), _
        | SynExpr.DotIndexedGet (objectExpr = inner), _
        | SynExpr.App (flag = ExprAtomicFlag.Atomic; funcExpr = inner; argExpr = SynExpr.ArrayOrListComputed _), _
        | SynExpr.Downcast (expr = inner), _
        | SynExpr.Upcast (expr = inner), _
        | SynExpr.Typed (expr = inner), _
        | SynExpr.Paren (expr = inner), _ -> objectOf inner
        | _ -> []
    let assigned ids =
        match ids with
        | [ name: Ident ] when not (locals.Contains name.idText) -> [ Self; Named name.idText ]
        | [ self; field ] when isSelf self -> Self :: (if locals.Contains field.idText then [] else [ Named field.idText ])
        | _ -> ownerOf ids
    /// The receiver a method is called on, where f names one.
    let rec called f =
        LargeStack.guard ()
        match f, path f with
        | SynExpr.TypeApp (expr = inner), _ -> called inner
        | _, (_ :: _ :: _ as ids) -> ownerOf ids
        | SynExpr.DotGet (expr = inner), _ -> objectOf inner
        | _ -> []
    /// The receivers args hand to a call, alone or in a tuple.
    let rec handed args =
        LargeStack.guard ()
        match args with
        | SynExpr.Paren (expr = inner)
        | SynExpr.Typed (expr = inner) -> handed inner
        | SynExpr.Tuple (exprs = es) -> List.collect handed es
        | _ ->
            match path args with
            | [ i ] when isSelf i -> [ Self ]
            | [ i ] -> [ Named i.idText ]
            | [ self; field ] when isSelf self && not (locals.Contains field.idText) -> [ Named field.idText ]
            | _ -> []
    /// What e may change itself: by <-, by a method called on a receiver, or by
    /// a call that is handed one.
    let ownWrites e =
        match e with
        | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = ids)) -> assigned ids
        | SynExpr.DotSet (targetExpr = target; longDotId = SynLongIdent (id = ids)) ->
            match path target with
            | [] -> objectOf target
            | before -> assigned (before @ ids)
        | SynExpr.NamedIndexedPropertySet (longDotId = name) -> objectOf (SynExpr.LongIdent (false, name, None, e.Range))
        | SynExpr.DotNamedIndexedPropertySet (targetExpr = target)
        | SynExpr.Set (targetExpr = target)
        | SynExpr.DotIndexedSet (objectExpr = target) -> objectOf target
        | SynExpr.AddressOf (expr = target) ->
            match path target with
            | [] -> objectOf target
            | ids -> assigned ids
        | Infix ("op_PipeRight", arg, f)
        | Infix ("op_PipeLeft", f, arg) -> called f @ handed arg
        | SynExpr.New (expr = arg) -> handed arg
        | Infix _ -> []
        | SynExpr.App (isInfix = false; funcExpr = f; argExpr = arg) -> called f @ handed arg
        | _ -> []
    /// What evaluating e may change, lambdas aside.
    let changedBy e =
        let writes = ResizeArray<Receiver> ()
        let rec walk e =
            LargeStack.guard ()
            match e with
            | SynExpr.Lambda _
            | SynExpr.MatchLambda _ -> ()
            | _ ->
                writes.AddRange (ownWrites e)
                for c in children e do walk c
        walk e
        List.ofSeq (Seq.distinct writes)
    let valued target name value =
        match copy target name (sourceOf value) with
        | [] -> [ Changes (changedBy value) ]
        | copies -> List.map Copies copies
    let named target arg =
        match arg with
        | Infix ("op_Equality", SynExpr.Ident name, value) -> valued target name value
        | other -> [ Changes (changedBy other) ]
    let arguments target args =
        match args with
        | SynExpr.Paren (expr = SynExpr.Tuple (exprs = es)) -> es |> List.collect (named target)
        | SynExpr.Paren (expr = e) -> named target e
        | _ -> []
    /// The copy a statement is.
    let rec assignment e =
        LargeStack.guard ()
        let copied ids value =
            match memberOf ids with
            | Some (target, _) ->
                // next <- next.next puts another object in next's place
                (copy target (List.last ids) (sourceOf value) |> List.map Copies) @ [ Changes (assigned ids |> List.filter ((<>) target)) ]
            | None -> []
        match e with
        | SynExpr.Paren (expr = inner)
        | SynExpr.Do (expr = inner) -> assignment inner
        | SynExpr.LongIdentSet (longDotId = SynLongIdent (id = ids); expr = value) -> copied ids value
        | SynExpr.DotSet (targetExpr = target; longDotId = SynLongIdent (id = ids); rhsExpr = value) when not (path target).IsEmpty -> copied (path target @ ids) value
        | _ -> []
    /// The copies e makes to an object it builds, not those of its parts, with
    /// what the other values it is given may change between them.
    let building e =
        match e with
        | SynExpr.Record (recordFields = fs) ->
            let target = created "record" e.Range
            [ for SynExprRecordField (fieldName = (SynLongIdent (id = ids), _); expr = value) in fs do
                  match value with
                  | Some value when not ids.IsEmpty -> yield! valued target (List.last ids) value
                  | _ -> () ]
        | SynExpr.App (isInfix = false; funcExpr = SynExpr.Ident t; argExpr = args) when constructs t -> arguments (created t.idText e.Range) args
        | SynExpr.New (targetType = t; expr = args) -> arguments (created (typeName t) e.Range) args
        | _ -> []
    let blocks = ResizeArray<CopyStatement array> ()
    let rec block (statements: struct (range * SynExpr list) list) =
        let read = [| for struct (at, parts) in statements -> { Line = at.StartLine; EndLine = at.EndLine; Steps = stepsOf parts } |]
        if read |> Array.sumBy (fun s -> (CopyStep.copies s.Steps).Length) >= 2 then blocks.Add read
    /// A statement's own copies; a nested sequence, a lambda, a branch or a
    /// loop's body is a block of its own.
    and stepsOf parts =
        let found = ResizeArray<CopyStep> ()
        let rec walk e =
            LargeStack.guard ()
            match e with
            | SynExpr.Sequential _
            | SynExpr.LetOrUse _ -> block (sequence e)
            | SynExpr.Lambda _ -> for c in children e do block (sequence c)
            | SynExpr.IfThenElse (ifExpr = condition; thenExpr = yes; elseExpr = no) ->
                walk condition
                block (sequence yes)
                Option.iter (sequence >> block) no
            | SynExpr.Match (expr = matched; clauses = cases)
            | SynExpr.MatchBang (expr = matched; clauses = cases) ->
                walk matched
                branches cases
            | SynExpr.MatchLambda (matchClauses = cases) -> branches cases
            | SynExpr.TryWith (tryExpr = tried; withCases = cases) ->
                block (sequence tried)
                branches cases
            | SynExpr.TryFinally (tryExpr = tried; finallyExpr = last) ->
                block (sequence tried)
                block (sequence last)
            | SynExpr.While (whileExpr = condition; doExpr = body)
            | SynExpr.WhileBang (whileExpr = condition; doExpr = body)
            | SynExpr.ForEach (enumExpr = condition; bodyExpr = body) ->
                walk condition
                block (sequence body)
            | SynExpr.For (identBody = first; toBody = last; doBody = body) ->
                walk first
                walk last
                block (sequence body)
            | _ ->
                found.AddRange (building e)
                for c in children e do walk c
        and branches cases =
            for SynMatchClause (whenExpr = guard; resultExpr = result) in cases do
                Option.iter walk guard
                block (sequence result)
        List.iter walk parts
        List.collect assignment parts @ List.ofSeq found
    /// Each statement's place and the expressions in it. A let is one, and
    /// what follows it the next.
    and sequence e =
        let statements = ResizeArray<struct (range * SynExpr list)> ()
        let mutable rest = e
        let mutable going = true
        while going do
            match rest with
            | SynExpr.Sequential (expr1 = a; expr2 = b) ->
                statements.Add (struct (a.Range, [ a ]))
                rest <- b
            | SynExpr.LetOrUse (bindings = bindings; body = body) ->
                let at = bindings |> List.map _.RangeOfBindingWithRhs |> List.reduce Range.unionRanges
                statements.Add (struct (at, bindings |> List.filter (isHelperBinding >> not) |> List.map bindingExpr))
                rest <- body
            | last ->
                statements.Add (struct (last.Range, [ last ]))
                going <- false
        List.ofSeq statements
    block (sequence e)
    List.ofSeq blocks

let rec private unitsOf (ctx: Context) container kind isPrivate pinned (b: SynBinding) : ParsedUnit list =
    let (SynBinding (headPat = head; expr = body; attributes = attrLists)) = b
    let r = b.RangeOfBindingWithRhs
    let name = headName head |> Option.defaultValue "<binding>"
    let helpers = helpersIn body
    let helperRanges = helpers |> List.map _.RangeOfBindingWithRhs
    let ts = ownTokens ctx r helperRanges
    let ofKind kinds = textsOfKind kinds ts
    let attrs = attributeNames b
    let display = if container = "" then name else container + "." + name
    let locals = boundNames b |> Set.remove name
    // the name it declares, and the self identifier before it, aren't references
    let declared =
        match head with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = ids)) -> ids
        | SynPat.Named (ident = SynIdent (ident, _)) -> [ ident ]
        | _ -> []
        |> List.map (fun i -> i.idRange.StartLine, i.idRange.StartColumn + 1)
        |> Set.ofList
    let selves =
        match head with
        | SynPat.LongIdent (longDotId = SynLongIdent (id = [ receiver; _ ])) when receiver.idText <> "_" -> ctx.Fields.Selves.Add receiver.idText
        | _ -> ctx.Fields.Selves
    let referring = ts |> List.filter (fun t -> not (declared.Contains (t.Line, t.Column)))
    let self =
        { Name = name
          Kind = (if attrs |> List.exists (isTestAttribute ctx.Marks "fs") then "test" else kind)
          Container = container
          FieldOwner = ctx.Fields.Owner
          Line = r.StartLine
          Column = r.StartColumn + 1
          EndLine = r.EndLine
          EndColumn = r.EndColumn + 1
          Helpers = helperRanges |> List.map (fun h -> h.StartLine, h.EndLine)
          Params = paramCount b
          Private = isPrivate
          Pinned = pinned || not attrs.IsEmpty || overrides b || name.StartsWith "op_" || name.StartsWith "|"
          Fixture = isFixture "fs" kind name attrs
          Operators = ofKind [ Keyword; Operator ]
          Operands = ofKind [ Identifier; Literal; StringLiteral ]
          Decisions = decisions body
          Flow = bodyFlow b
          Lloc = 1 + lloc body
          Tokens = normalize locals (match ts |> List.skipWhile (fun t -> t.Text <> name) with _ :: rest -> rest | [] -> ts)
          BodyTokens = bodyTokens structure (locals + selves) ctx.NameUses { ctx.Fields with Selves = selves } (ts |> List.filter (inRange body.Range) |> List.map unescaped)
          CopyBlocks = copyBlocks ctx.NameUses ctx.Fields.Bare (locals + ctx.Captured) selves body
          Spellings = Map.empty
          Term = termOf ctx locals helperRanges body
          References = references locals referring
          TestFacts =
            if attrs |> List.exists (isTestAttribute ctx.Marks "fs") then
                let text = rangeText ctx.Lines
                let own = attributeUses text attrLists
                Some
                    { Id = testId ctx name
                      Attributes = attrs |> List.filter (isTestAttribute ctx.Marks "fs")
                      Traits = own @ ctx.TypeAttributes |> List.map (fun (a, args) -> a, args |> List.map _.Text) |> traits "fs"
                      Parameterized = paramCount b > 0
                      Invocations = testInvocations text [] body
                      Skip = skipOf "fs" ctx.Marks own ctx.TypeAttributes
                      TimeoutMs = timeoutOf "fs" ctx.Marks own
                      Empty = isUnit body
                      ChecksResult = false
                      AssemblyPrefixed = false
                      Source = text (attrLists |> List.map _.Range |> List.fold Range.unionRanges r) }
            else None }
    let inner = { ctx with Fields = { ctx.Fields with Selves = selves }; Captured = locals + ctx.Captured }
    self :: (helpers |> List.collect (unitsOf inner display "local-function" true false))

// --- tests written as values ---------------------------------------------

/// A test read from a [<Tests>] value: the labels from the value down to its
/// own, the expression that makes it, from its function's name on, and the
/// arguments after its label.
type private ValueCase =
    { Labels: string list
      Form: SynExpr
      Body: SynExpr list
      Property: bool
      Pending: bool
      /// The helpers its enclosing lists bind between their tests.
      Helpers: SynBinding list }

let private label (e: SynExpr) =
    match stripTyped e with
    | SynExpr.Const (SynConst.String (text = t), _) -> Some t
    | _ -> None

/// The form an expression applies and its arguments, a pipe's function applied to what it pipes.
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
        | SynExpr.LetOrUse (isBang = false; bindings = bs; body = body) ->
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
/// bind between tests.
let private valueCases (v: ValueTests) (root: SynExpr) =
    let cases = ResizeArray<ValueCase> ()
    let rest = ResizeArray<SynExpr> ()
    let helpers = ResizeArray<SynBinding> ()
    let rec read labels pending scope (e: SynExpr) =
        LargeStack.guard ()
        let e = stripTyped e
        match applied v e with
        | Some (Sequenced, [ inner ]) -> read labels pending scope inner
        | Some (Group p, [ name; list ]) when (label name).IsSome ->
            match items list with
            | Some (xs, lets) ->
                let own = lets |> List.filter isHelperBinding
                helpers.AddRange own
                for b in lets do
                    if not (isHelperBinding b) then rest.Add (bindingExpr b)
                xs |> List.iter (read ((label name).Value :: labels) (pending || p) (own @ scope))
            | None -> rest.Add e
        | Some (Case (at, property, p), args) when args.Length > at + 1 && (label args[at]).IsSome ->
            cases.Add
                { Labels = List.rev ((label args[at]).Value :: labels)
                  Form = e
                  Body = List.skip (at + 1) args
                  Property = property
                  Pending = pending || p
                  Helpers = scope }
        | _ -> rest.Add e
    read [] false [] root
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
    let self =
        { Name = name
          Kind = "test"
          Container = container
          FieldOwner = ctx.Fields.Owner
          Line = r.StartLine
          Column = r.StartColumn + 1
          EndLine = r.EndLine
          EndColumn = r.EndColumn + 1
          Helpers = helperRanges |> List.map (fun h -> h.StartLine, h.EndLine)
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
          BodyTokens = bodyTokens structure locals ctx.NameUses ctx.Fields (body |> List.map unescaped)
          CopyBlocks = c.Body |> List.collect (copyBlocks ctx.NameUses ctx.Fields.Bare locals ctx.Fields.Selves)
          Spellings = Map.empty
          Term =
            match c.Body |> List.choose (termOf ctx locals helperRanges) with
            | [] -> None
            | terms -> Some (List.reduce Terms.merge terms)
          References = references locals body
          TestFacts =
            Some
                { Id = String.concat v.Joiner c.Labels
                  Attributes = []
                  Traits = []
                  Parameterized = c.Property
                  Invocations = c.Body |> List.collect (testInvocations text c.Helpers)
                  Skip = if c.Pending then Some { Reason = None } else None
                  TimeoutMs = None
                  Empty = emptyBody c.Body
                  ChecksResult = c.Property
                  AssemblyPrefixed = c.Labels.Length = 1
                  Source = text r } }
    self :: (helpers |> List.collect (unitsOf ctx (container + "." + name) "local-function" true false))

/// Does a binding hold tests as a value: one without arguments [<Tests>] marks,
/// in a file that opens Expecto or Fuchu?
let private testsValue (ctx: Context) (b: SynBinding) =
    match ctx.ValueTests, b with
    | Some v, SynBinding (headPat = head) when not (hasArgs b) && attributeNames b |> List.contains "Tests" ->
        headName head |> Option.map (fun name -> v, name)
    | _ -> None

let private longName (ids: Ident list) = ids |> List.map _.idText |> String.concat "."

type private Collected =
    { Units: ParsedUnit list
      Top: SynExpr list
      Namespaces: string list
      Imports: string list
      Declares: string list }

let private empty = { Units = []; Top = []; Namespaces = []; Imports = []; Declares = [] }

let private (++) a b =
    { Units = a.Units @ b.Units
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
        Units = owned |> List.collect (fun (name, e) -> helpersIn e |> List.collect (unitsOf ctx (inside name) "local-function" true false))
        Top = owned |> List.map snd }

let private letBindings ctx container classLet (bs: SynBinding list) =
    let functions, values = bs |> List.partition hasArgs
    let inside name = if container = "" then name else container + "." + name
    let read = values |> List.map (fun b -> b, if classLet then None else testsValue ctx b)
    let values = read |> List.filter (snd >> Option.isNone) |> List.map fst
    { empty with Units = functions |> List.collect (fun b -> unitsOf ctx container "function" (classLet || isPrivateBinding b) false b) }
    ++ topLevel ctx container (values |> List.map (fun (SynBinding (headPat = head; expr = e)) -> headName head, e))
    ++ (read
        |> List.choose (fun (b, found) -> found |> Option.map (fun (v, name) -> b, v, name))
        |> List.map (fun (b, v, name) ->
            let cases, rest, helpers = valueCases v (bindingExpr b)
            { empty with
                Units =
                    (cases |> List.collect (caseUnits ctx v (inside name)))
                    @ (helpers |> List.collect (unitsOf ctx (inside name) "local-function" true false)) }
            ++ topLevel ctx container (rest |> List.map (fun e -> Some name, e)))
        |> List.fold (++) empty)

let private memberKind (SynBinding (headPat = head; valData = SynValData (memberFlags = flags)) as b) =
    match flags with
    | Some f when f.MemberKind = SynMemberKind.Constructor -> "constructor"
    | _ when isProperty b && headName head = Some "Item" -> "indexer"
    | _ when isProperty b -> "property"
    | _ -> "method"

let private memberUnits ctx container pinned (b: SynBinding) =
    unitsOf ctx container (memberKind b) (isPrivateBinding b) pinned b

let rec private members ctx container (ms: SynMemberDefn list) =
    ms
    |> List.map (function
        | SynMemberDefn.Member (b, _) -> { empty with Units = memberUnits ctx container false b }
        | SynMemberDefn.GetSetMember (get, set, r, _) ->
            let accessors = (Option.toList get @ Option.toList set) |> List.map (memberUnits ctx container false)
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
                          CopyBlocks = g.CopyBlocks @ s.CopyBlocks
                          Spellings = Map.fold (fun m k v -> Map.add k v m) s.Spellings g.Spellings
                          Term = Terms.merge <!> g.Term <*> s.Term <|> g.Term <|> s.Term
                          References = g.References @ s.References } ]
                | units -> units
                |> List.map (fun u -> { u with Line = r.StartLine; Column = r.StartColumn + 1; EndLine = r.EndLine; EndColumn = r.EndColumn + 1 })
            { empty with Units = property @ (accessors |> List.collect List.tail) }
        | SynMemberDefn.LetBindings (bindings = bs) -> letBindings ctx container true bs
        | SynMemberDefn.Interface (members = Some ms) ->
            let inner = members ctx container ms
            { inner with Units = inner.Units |> List.map (fun u -> { u with Pinned = true }) }
        | SynMemberDefn.AutoProperty (ident = ident; synExpr = e) -> topLevel ctx container [ Some ident.idText, e ]
        | _ -> empty)
    |> List.fold (++) empty

/// Constructor parameters and let values are reached by name, members and
/// record fields only through a self identifier. A let with arguments is a
/// function, and locals in initializers belong to those expressions.
let private fields owner (repr: SynTypeDefnRepr) (ms: SynMemberDefn list) : FieldScope =
    let names (p: SynPat) =
        match p with
        | SynPat.Named (ident = SynIdent (i, _)) -> Set.singleton i.idText
        | _ -> boundNames p
    let property (SynBinding (headPat = head)) = headName head |> Option.toList
    let bare =
        seq {
            for m in ms do
                match m with
                | SynMemberDefn.ImplicitCtor (ctorArgs = args) -> yield! names args
                | SynMemberDefn.LetBindings (bindings = bs) ->
                    for SynBinding (headPat = head) as b in bs do
                        if not (hasArgs b) then
                            match headName head with
                            | Some name -> yield name
                            | None -> yield! names head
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
                | SynMemberDefn.ValField (fieldInfo = SynField (idOpt = Some i)) -> yield i.idText
                // The parser calls a getter written as member x.P = ... a
                // Member. Its empty argument list distinguishes it from x.P().
                | SynMemberDefn.Member (SynBinding (headPat = (SynPat.LongIdent (argPats = SynArgPats.Pats []) as head)), _) ->
                    yield! headName head |> Option.toList
                | SynMemberDefn.GetSetMember (get, set, _, _) ->
                    for b in Option.toList get @ Option.toList set do yield! property b
                | _ -> ()
        }
    let selves =
        ms |> List.choose (function SynMemberDefn.ImplicitCtor (selfIdentifier = Some self) -> Some self.idText | _ -> None)
    { Owner = owner; Bare = Set.ofSeq bare; Qualified = Set.ofSeq qualified; Selves = Set.ofList selves }

let private typeDefn ctx container (SynTypeDefn (implicitConstructor = ctor; typeInfo = SynComponentInfo (attributes = attrs; longId = ids; typeParams = typars); typeRepr = repr; members = ms)) =
    let name = longName ids
    let inner = if container = "" then name else container + "." + name
    let arity = typars |> Option.map (fun (t: SynTyparDecls) -> t.TyparDecls.Length) |> Option.defaultValue 0
    let ctx = { ctx with Types = ctx.Types @ [ (if arity > 0 then $"{name}`{arity}" else name) ]; TypeAttributes = ctx.TypeAttributes @ attributeUses (rangeText ctx.Lines) attrs }
    let reprMembers =
        match repr with
        | SynTypeDefnRepr.ObjectModel (members = rms) -> rms
        | _ -> []
    let all = reprMembers @ ms
    let ctx = { ctx with Fields = fields (String.concat "." (ctx.Namespace :: ctx.Types)) repr (Option.toList ctor @ all) }
    { members ctx inner all with Declares = [ name ] }

let rec private decls ctx container (ds: SynModuleDecl list) =
    ds
    |> List.map (function
        | SynModuleDecl.Let (_, bs, _) -> letBindings ctx container false bs
        | SynModuleDecl.Types (defns, _) -> defns |> List.map (typeDefn ctx container) |> List.fold (++) empty
        | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (attributes = attrs; longId = ids); decls = inner) ->
            let name = longName ids
            let full = if container = "" then name else container + "." + name
            decls { ctx with Types = ctx.Types @ [ name ]; TypeAttributes = ctx.TypeAttributes @ attributeUses (rangeText ctx.Lines) attrs } full inner ++ { empty with Declares = [ name ]; Namespaces = [ full ] }
        | SynModuleDecl.Expr (e, _) -> topLevel ctx container [ None, e ]
        | SynModuleDecl.Open (SynOpenDeclTarget.ModuleOrNamespace (SynLongIdent (id = ids), _), _) -> { empty with Imports = [ longName ids ] }
        | SynModuleDecl.NamespaceFragment m -> moduleOrNamespace ctx m
        | _ -> empty)
    |> List.fold (++) empty

and private moduleOrNamespace ctx (SynModuleOrNamespace (longId = ids; kind = kind; decls = ds; attribs = attrs)) =
    let full = longName ids
    let ctx =
        if kind.IsModule then { ctx with Namespace = longName (List.truncate (ids.Length - 1) ids); Types = [ (List.last ids).idText ]; TypeAttributes = attributeUses (rangeText ctx.Lines) attrs }
        else { ctx with Namespace = full; Types = []; Fields = FieldScope.empty; TypeAttributes = [] }
    let inner = decls ctx (if kind.IsModule then full else "") ds
    let declared =
        if kind.IsModule then
            { empty with Declares = [ (List.last ids).idText ]; Namespaces = [ full; longName (List.truncate (ids.Length - 1) ids) ] }
        else { empty with Namespaces = [ full ] }
    inner ++ declared

// --- lint -----------------------------------------------------------------

/// The name a handler's pattern gives the caught exception: ex, :? E as ex.
let rec private caughtName =
    function
    | SynPat.Named (ident = SynIdent (id, _))
    | SynPat.As (rhsPat = SynPat.Named (ident = SynIdent (id, _))) -> Some id.idText
    | SynPat.Paren (p, _)
    | SynPat.Typed (p, _, _) -> caughtName p
    | _ -> None

let private failers = set [ "failwith"; "failwithf"; "invalidOp"; "invalidArg"; "nullArg" ]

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
    | SynExpr.LetOrUse (bindings = bs; body = body) ->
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
    |> List.filter (fun (t, canCarry) ->
        match name with
        | Some n -> not (passesWhole n t)
        | None -> canCarry)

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

/// The // comments alone on their lines (line, column, text after the
/// slashes), doc comments left out.
let private lineComments (lines: string array) (lexemes: Lexeme list) =
    lexemes
    |> List.filter (fun l -> l.Class = FSharpTokenCharKind.LineComment)
    |> List.groupBy _.Token.Line
    |> List.choose (fun (line, ls) ->
        let column = (ls |> List.minBy _.Token.Column).Token.Column
        let text = lines[line - 1]
        let comment = text.Substring (column - 1)
        let doc = comment.StartsWith "///" && not (comment.StartsWith "////")
        if String.IsNullOrWhiteSpace (text.Substring (0, column - 1)) && comment.StartsWith "//" && not doc then
            Some (line, column, comment.TrimStart '/')
        else None)

let private lints path (nodes: obj seq) =
    let at rule (r: range) = Lint.finding path r.StartLine (r.StartColumn + 1) rule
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
        match logicalCount c with
        | count when count >= Lint.conditionLimit -> [ Lint.complexCondition path c.Range.StartLine (c.Range.StartColumn + 1) count ]
        | _ -> []
    [ for o in nodes do
              match o with
              | :? SynMatchClause as SynMatchClause (whenExpr = Some guard) -> yield! complex guard
              | :? SynExpr as x ->
                  match x with
                  | SynExpr.IfThenElse (ifExpr = c)
                  | SynExpr.While (whileExpr = c)
                  | SynExpr.WhileBang (whileExpr = c) -> yield! complex c
                  | Infix (("op_Equality" | "op_Inequality"), l, r) when isBool l || isBool r -> yield at "bool-literal-comparison" x.Range
                  | Infix (("op_Equality" | "op_Inequality" | "op_GreaterThan"), l, r) when (isLength l && isZero r) || (isZero l && isLength r) ->
                      yield at "length-for-empty" x.Range
                  | Infix ("op_Append", SynExpr.Ident _, r) when single r -> yield at "list-append-single" x.Range
                  | SynExpr.TryWith (withCases = cs) ->
                      if cs |> List.exists swallows then yield at "empty-catch" x.Range
                      for t, canCarry in cs |> List.collect droppingCaught do
                          let f = at "throw-without-inner" t.Range
                          yield if canCarry then f else { f with Message = "failwith can't carry the caught exception: raise one built with it as the inner exception" }
                  | _ -> ()
              | _ -> () ]
    |> List.distinct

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
    let ctx = { Path = path; Code = Array.ofList code; Lines = lines; LineStarts = lineStarts; Namespace = ""; Marks = marks; Types = []; NameUses = nameUsesIn resolved tree; Fields = FieldScope.empty; Captured = Set.empty; TypeAttributes = []; ValueTests = valueTestsIn tree }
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
            line, first.Token.Column, lines[line - 1].Substring (first.Token.Column - 1))
    let extents =
        let fromUnits = collected.Units |> List.map (fun u -> u.Line, u.EndLine)
        let fromTop = collected.Top |> List.map (fun e -> e.Range.StartLine, e.Range.EndLine)
        fromUnits @ fromTop
    { Namespaces = collected.Namespaces |> List.filter ((<>) "") |> List.distinct
      Imports = collected.Imports |> List.distinct
      Declares = collected.Declares |> List.distinct
      Mentions = mentions code
      TopDecisions = collected.Top |> List.collect decisions
      TopFlow = collected.Top |> List.map (flowOf None) |> Cognitive.sequence
      Units = collected.Units
      Tokens = normalize (boundNames tree) code
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Lints = lints path (everything (fun _ -> true) tree) @ Lint.commentedOutCode path looksLikeCode (lineComments lines lexemes) }

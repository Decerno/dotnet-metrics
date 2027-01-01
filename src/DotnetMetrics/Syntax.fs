/// What the language adapters share: token kinds, the normalized token stream
/// compression measures, Halstead counting and ignore markers.
module DotnetMetrics.Syntax

open System.Text.RegularExpressions
open FSharpPlus

type TokenKind =
    | Identifier
    | Literal
    | StringLiteral
    | Keyword
    | Operator
    | Closing

type Token =
    { Kind: TokenKind; Text: string; Line: int; Column: int }
    member t.Position = { SourcePosition.Line = t.Line; SourcePosition.Column = t.Column }

/// The texts of the tokens of the given kinds, in order.
let textsOfKind kinds (tokens: Token list) = tokens |> List.filter (fun t -> List.contains t.Kind kinds) |> List.map _.Text

/// Does a string piece starting at t carry on the one ending at last?
/// The F# tokenizer splits a literal into pieces, line by line.
let private continues (t: Token) (last: SourcePosition) =
    t.Position = last || (t.Line > last.Line && t.Column = 1)

/// The tokens with each string, however many pieces it is read in, its first piece alone.
let private literals (tokens: Token seq) =
    tokens
    |> Seq.fold
        (fun (acc, piece) t ->
            let ending = Some { SourcePosition.Line = t.Line; SourcePosition.Column = t.Column + t.Text.Length }
            match t.Kind, piece with
            | StringLiteral, Some last when continues t last -> acc, ending
            | StringLiteral, _ -> t :: acc, ending
            | _ -> t :: acc, None)
        ([], None)
    |> fst
    |> List.rev

/// Code without its spelling: locals numbered $0, $1... by first appearance,
/// every string one placeholder.
let normalize (locals: Set<string>) (tokens: Token seq) =
    let ids = System.Collections.Generic.Dictionary<string, int> ()
    let local name =
        match ids.TryGetValue name with
        | true, i -> $"${i}"
        | _ ->
            ids[name] <- ids.Count
            $"${ids.Count - 1}"
    literals tokens
    |> List.map (fun t ->
        match t.Kind with
        | StringLiteral -> "\"\""
        | Identifier when locals.Contains t.Text -> local t.Text
        | _ -> t.Text)

/// Structure as clone windows read it: keywords other than a language's
/// operators, literals, closers, and the texts the language adds.
let structural (operators: Set<string>) (texts: Set<string>) (t: Token) =
    match t.Kind with
    | Keyword -> not (operators.Contains t.Text)
    | Literal
    | StringLiteral
    | Closing -> true
    | Identifier
    | Operator -> texts.Contains t.Text

/// Where a body names fields and the self qualifiers before them, line and
/// column.
type FieldRoles = System.Collections.Generic.Dictionary<SourcePosition, BodyRole>

let private qualifiers = set [ "."; "?." ]

/// What a name says where it is not a value: a label (a named argument, an
/// initializer's member, a record label), a type, the type F# constructs by
/// applying its name, or the method a call invokes.
/// Where one name says two, the later case wins.
type NameUse =
    | Call = 0uy
    | Constructor = 1uy
    | Label = 2uy
    | TypeName = 3uy

/// The names of a body that say something other than a value, by where they
/// start: line and column.
type NameUses = System.Collections.Generic.Dictionary<SourcePosition, NameUse>

let addUse (uses: NameUses) at (said: NameUse) =
    match uses.TryGetValue at with
    | true, known when known >= said -> ()
    | _ -> uses[at] <- said

/// A body as clone windows read it: every string one placeholder, locals
/// marked for each window to number, and locals and what the language calls
/// structure marked as such. A name after a qualifier, or at one of labels
/// (a named argument, an initializer's member, a type), is never a local.
/// uses and fields change nothing but roles: a type or label is neither local
/// nor field, and a call or constructor keeps its role only where it is neither.
let bodyTokens (structure: Token -> bool) (locals: Set<string>) (labels: Set<SourcePosition>) (uses: NameUses) (fields: FieldRoles) (tokens: Token seq) : BodyToken array =
    let ts = literals tokens |> Array.ofList
    ts
    |> Array.mapi (fun i t ->
        match t.Kind with
        | StringLiteral -> { BodyToken.Line = t.Line; Text = "\"\""; Window = WindowKind.Structure; Role = BodyRole.Other }
        | _ ->
            let local =
                t.Kind = Identifier
                && locals.Contains t.Text
                && not (i > 0 && qualifiers.Contains ts[i - 1].Text)
                && not (labels.Contains t.Position)
            let at = t.Position
            let role =
                match uses.TryGetValue at, fields.TryGetValue at with
                | (true, NameUse.TypeName), _ -> BodyRole.TypeName
                | (true, NameUse.Label), _ -> BodyRole.Other
                | (true, NameUse.Call), (true, BodyRole.Other) -> BodyRole.Call
                | (true, NameUse.Constructor), (true, BodyRole.Other) -> BodyRole.TypeName
                | _, (true, role) -> role
                | _ when local -> BodyRole.Local
                | (true, NameUse.Constructor), _ -> BodyRole.TypeName
                | (true, _), _ -> BodyRole.Call
                | _ -> BodyRole.Other
            let window =
                if local then WindowKind.Local
                elif structure t then WindowKind.Structure
                else WindowKind.Content
            { BodyToken.Line = t.Line; Text = System.String.Intern t.Text; Window = window; Role = role })

let private marker = Regex ("^(?://+|/\\*+|\\(\\*+|'+|[Rr][Ee][Mm]\\b)[ \\t]*dotnet-metrics:ignore\\b(?:[ \\t]+([a-z0-9\\-, \\t]+))?")

/// The ignore markers among comments (line, column, text). A marker covers the
/// widest of the extents (first line, last line) that start first after it,
/// with nothing but blank and comment lines between.
let ignoreMarkers (classes: LineClass array) (extents: LineRange list) (comments: (SourcePosition * string) seq) =
    let onlyGapsBetween a b =
        seq { a + 1 .. b - 1 } |> Seq.forall (fun l -> l < 1 || l > classes.Length || classes[l - 1] <> Code)
    comments
    |> Seq.choose (fun (position, text) ->
        let line = position.Line
        let m = marker.Match text
        if not m.Success then None
        else
            let rules =
                if m.Groups[1].Success then
                    match m.Groups[1].Value.Split ([| ','; ' '; '\t' |], System.StringSplitOptions.RemoveEmptyEntries) with
                    | [||] -> None
                    | names -> Some (Set.ofArray names)
                else None
            let following = extents |> List.filter (fun r -> r.FromLine > line && onlyGapsBetween line r.FromLine)
            let lines =
                match following with
                | [] -> { FromLine = line + 1; ToLine = line + 1 }
                | _ -> following |> List.minBy (fun r -> r.FromLine, -r.ToLine)
            Some { Position = position; Lines = lines; Rules = rules })
    |> List.ofSeq

/// The class of each line from what each holds: code anywhere makes it code.
let lineClasses lineCount (code: int seq) (comment: int seq) =
    let classes = Array.create lineCount Blank
    for l in comment do
        if l >= 1 && l <= lineCount then classes[l - 1] <- Comment
    for l in code do
        if l >= 1 && l <= lineCount then classes[l - 1] <- Code
    classes

let lineCount (source: string) =
    if source.Length = 0 then 0
    else
        let n = source |> Seq.filter ((=) '\n') |> Seq.length
        if source.EndsWith "\n" then n else n + 1

/// The names code refers to: a name, or Qualifier.name when it follows a dot
/// after another name. Locals are left out, since they can't be functions
/// elsewhere.
let references (locals: Set<string>) (tokens: Token list) =
    let rec go acc =
        function
        | { Kind = Identifier; Text = q } :: { Kind = Operator; Text = "." } :: ({ Kind = Identifier; Text = n } :: _ as rest) ->
            go ((q + "." + n) :: (if locals.Contains q then [] else [ q ]) @ acc) (List.tail rest)
        | { Kind = Identifier; Text = n } :: rest -> go (if locals.Contains n then acc else n :: acc) rest
        | _ :: rest -> go acc rest
        | [] -> List.rev acc
    go [] tokens

/// The last segment of a reference.
let referenceName (reference: string) =
    match reference.LastIndexOf '.' with
    | -1 -> reference
    | i -> reference.Substring (i + 1)

/// Does code in a language name things regardless of case, as VB does?
let caseInsensitive (language: SourceLanguage) = language = SourceLanguage.VisualBasic

let private comparison language =
    if caseInsensitive language then System.StringComparison.OrdinalIgnoreCase else System.StringComparison.Ordinal

/// Do two names mean the same thing to code in language?
let sameName language (a: string) (b: string) = System.String.Equals (a, b, comparison language)

/// Does name end with .suffix, or equal it, to code in language?
let endsWithName language (name: string) (suffix: string) =
    sameName language name suffix || name.EndsWith ("." + suffix, comparison language)

/// A name as a key that code in language would look it up by.
let nameKey language (name: string) = if caseInsensitive language then name.ToLowerInvariant () else name

let mentions (tokens: Token seq) =
    tokens |> Seq.filter (fun t -> t.Kind = Identifier) |> Seq.countBy _.Text |> Map.ofSeq

/// The attributes that mark a test unless a project names more.
let testAttributes =
    set [ "Fact"; "Theory"; "Test"; "TestCase"; "TestCaseSource"; "TestMethod"; "DataTestMethod"; "Property"; "Tests" ]

/// An attribute's name as written, without namespace or Attribute suffix, to code in language.
let private shortAttributeName (comparison: System.StringComparison) (name: string) =
    let last = name.Split('.') |> Array.last
    if last.EndsWith ("Attribute", comparison) && last.Length > 9 then last.Substring (0, last.Length - 9) else last

/// An attribute's name as written, without namespace or Attribute suffix.
let attributeName name = shortAttributeName System.StringComparison.Ordinal name

let attributeNameIn language name = shortAttributeName (comparison language) name

/// Does an attribute name mark a test, to code in language, given the names that do?
let isTestAttribute (marks: Set<string>) language (name: string) = marks |> Set.exists (sameName language name)

/// The attributes that mark setup and teardown, which run around tests.
let fixtureAttributes =
    set [ "SetUp"; "TearDown"; "OneTimeSetUp"; "OneTimeTearDown"; "TestFixtureSetUp"; "TestFixtureTearDown"
          "TestInitialize"; "TestCleanup"; "ClassInitialize"; "ClassCleanup"; "AssemblyInitialize"; "AssemblyCleanup" ]

/// Does a test framework run a definition around tests without naming it, to code in language?
let isFixture language kind name (attributes: string list) =
    kind = DefinitionKind.Constructor
    || [ "Dispose"; "DisposeAsync"; "InitializeAsync" ] |> List.exists (sameName language name)
    || attributes |> List.exists (fun a -> fixtureAttributes |> Set.exists (sameName language a))

/// Text on one line, runs of whitespace one space.
let collapse (text: string) = Regex.Replace(text, @"\s+", " ").Trim ()

/// Lowercase hex SHA-256 of text, line endings made \n first.
let sourceHash (text: string) =
    let bytes = System.Text.Encoding.UTF8.GetBytes (text.Replace ("\r\n", "\n"))
    (System.Convert.ToHexString (System.Security.Cryptography.SHA256.HashData bytes)).ToLowerInvariant ()

/// The trait an attribute names, given its string arguments: Trait("k", "v")
/// is k=v, Category("c") and TestCategory("c") are Category=c.
let traitOf language (name: string) (args: string list) =
    match args with
    | [ key; value ] when sameName language name "Trait" -> Some $"{key}={value}"
    | [ value ] when sameName language name "Category" || sameName language name "TestCategory" -> Some $"Category={value}"
    | _ -> None

/// The name test runners give a test: its namespaces, the types around it joined by +, its own name.
let runnerName (namespaces: string list) (types: string list) name =
    namespaces @ [ String.concat "+" types; name ] |> List.filter ((<>) "") |> String.concat "."

/// The traits among attributes, each a name and its string arguments, sorted.
let traits language (attributes: (string * string list) seq) =
    attributes |> Seq.choose (fun (name, args) -> traitOf language name args) |> Seq.distinct |> Seq.sort |> List.ofSeq

/// An attribute argument: the property it sets, if it sets one, its text, a
/// string literal's decoded, and whether it's the null literal.
type AttributeArgument = { Name: string option; Text: string; IsNull: bool }

/// An attribute as tests read it: its name and its arguments.
type AttributeUse = string * AttributeArgument list

let private positional (args: AttributeArgument list) =
    args |> List.tryPick (fun a -> if a.Name.IsNone then Some a.Text else None)

let private setting language property (args: AttributeArgument list) =
    args |> List.tryFind (fun a -> a.Name |> Option.exists (sameName language property))

/// The skip a test's own attributes or, for Ignore, its types' mark: Skip on a
/// test attribute, Ignore, or Explicit, with the reason they give.
let testStatus language (marks: Set<string>) (own: AttributeUse list) (outer: AttributeUse list) =
    let reason args = { Reason = positional args |> Option.filter (System.String.IsNullOrWhiteSpace >> not) }
    let ownSkip (name, args) =
        if isTestAttribute marks language name then
            setting language "Skip" args |> Option.filter (fun a -> a.Text <> "" && not a.IsNull) |> Option.map (fun a -> { Reason = Some a.Text })
        elif sameName language name "Ignore" || sameName language name "Explicit" then Some (reason args)
        else None
    let typeSkip (name, args) = if sameName language name "Ignore" then Some (reason args) else None
    List.tryPick ownSkip own
    |> Option.orElseWith (fun () -> List.tryPick typeSkip outer)
    |> Option.map TestStatus.Pending
    |> Option.defaultValue TestStatus.Active

/// The time limit in milliseconds a test's attributes give as a literal:
/// Timeout on a test attribute, Timeout(ms) or MaxTime(ms).
let timeoutOf language (marks: Set<string>) (own: AttributeUse list) =
    // NumberStyles.None: digits alone, where tryParse would take "1,000" or "1e3"
    let ms (text: string) =
        Option.ofPair (System.Int32.TryParse (text, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture))
    own
    |> List.tryPick (fun (name, args) ->
        if isTestAttribute marks language name then setting language "Timeout" args |> Option.bind (fun a -> ms a.Text)
        elif sameName language name "Timeout" || sameName language name "MaxTime" then
            match args with
            | [ { Name = None; Text = text } ] -> ms text
            | _ -> None
        else None)

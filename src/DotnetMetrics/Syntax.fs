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

type Token = { Kind: TokenKind; Text: string; Line: int; Column: int }

/// The texts of the tokens of the given kinds, in order.
let textsOfKind kinds (tokens: Token list) = tokens |> List.filter (fun t -> List.contains t.Kind kinds) |> List.map _.Text

/// Does a string piece starting at t carry on the one ending at (line, column)?
/// The F# tokenizer splits a literal into pieces, line by line.
let private continues (t: Token) (line, column) =
    (t.Line = line && t.Column = column) || (t.Line > line && t.Column = 1)

/// The tokens with each string, however many pieces it is read in, its first piece alone.
let private literals (tokens: Token seq) =
    tokens
    |> Seq.fold
        (fun (acc, piece) t ->
            let ending = Some (t.Line, t.Column + t.Text.Length)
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

/// How a body reaches the fields of its own instance, in the adapter's spelling.
type FieldScope =
    { /// The type the fields belong to: its namespace, the types around it and
      /// how many type parameters each takes. Two types never share one.
      Owner: string
      /// Reached by an unqualified name.
      Bare: Set<string>
      /// Reached through a self qualifier.
      Qualified: Set<string>
      Selves: Set<string> }

module FieldScope =
    let empty = { Owner = ""; Bare = Set.empty; Qualified = Set.empty; Selves = Set.empty }

let private qualifiers = set [ "."; "?." ]

/// What a name says where it is not a value: a label (a named argument, an
/// initializer's member, a record label), a type, or the method a call invokes.
/// Where one name says two, the later case wins.
type NameUse =
    | Call = 0uy
    | Label = 1uy
    | TypeName = 2uy

/// The names of a body that say something other than a value, by where they
/// start: line and column.
type NameUses = System.Collections.Generic.Dictionary<struct (int * int), NameUse>

let addUse (uses: NameUses) line column (said: NameUse) =
    match uses.TryGetValue (struct (line, column)) with
    | true, known when known >= said -> ()
    | _ -> uses[struct (line, column)] <- said

/// A body as clone windows read it: every string one placeholder, locals
/// marked for each window to number, and locals and what the language calls
/// structure marked as such. A name after a qualifier, or a label or type
/// among uses, is never a local; only scope's fields are fields. A call or a
/// type keeps its role only where it is not a local or field.
let bodyTokens (structure: Token -> bool) (locals: Set<string>) (uses: NameUses) (scope: FieldScope) (tokens: Token seq) : BodyToken array =
    let ts = literals tokens |> Array.ofList
    let roles = Array.create ts.Length BodyRole.Other
    let qualified i = i > 0 && qualifiers.Contains ts[i - 1].Text
    for i in 0 .. ts.Length - 1 do
        let t = ts[i]
        if t.Kind = Identifier then
            match uses.TryGetValue (struct (t.Line, t.Column)) with
            | true, NameUse.Label -> ()
            | true, NameUse.TypeName -> roles[i] <- BodyRole.TypeName
            | found, said ->
                if not (qualified i) then
                    if locals.Contains t.Text then roles[i] <- BodyRole.Local
                    elif scope.Bare.Contains t.Text then roles[i] <- BodyRole.Field
                elif ts[i - 1].Text = "." && i >= 2 && scope.Selves.Contains ts[i - 2].Text && not (qualified (i - 2)) && scope.Qualified.Contains t.Text then
                    roles[i] <- BodyRole.Field
                    roles[i - 2] <- if roles[i - 2] = BodyRole.Local then BodyRole.SelfLocal else BodyRole.SelfQualifier
                if found && said = NameUse.Call && roles[i] = BodyRole.Other then roles[i] <- BodyRole.Call
    ts
    |> Array.mapi (fun i t ->
        let role = roles[i]
        { BodyToken.Line = t.Line
          Text = if t.Kind = StringLiteral then "\"\"" else System.String.Intern t.Text
          Role = role
          Structure = role = BodyRole.Local || role = BodyRole.SelfQualifier || role = BodyRole.SelfLocal || t.Kind = StringLiteral || structure t })

let private marker = Regex ("^(?://+|/\\*+|\\(\\*+|'+|[Rr][Ee][Mm]\\b)[ \\t]*dotnet-metrics:ignore\\b(?:[ \\t]+([a-z0-9\\-, \\t]+))?")

/// The ignore markers among comments (line, column, text). A marker covers the
/// widest of the extents (first line, last line) that start first after it,
/// with nothing but blank and comment lines between.
let ignoreMarkers (classes: LineClass array) (extents: (int * int) list) (comments: (int * int * string) seq) =
    let onlyGapsBetween a b =
        seq { a + 1 .. b - 1 } |> Seq.forall (fun l -> l < 1 || l > classes.Length || classes[l - 1] <> Code)
    comments
    |> Seq.choose (fun (line, column, text) ->
        let m = marker.Match text
        if not m.Success then None
        else
            let rules =
                if m.Groups[1].Success then
                    match m.Groups[1].Value.Split ([| ','; ' '; '\t' |], System.StringSplitOptions.RemoveEmptyEntries) with
                    | [||] -> None
                    | names -> Some (Set.ofArray names)
                else None
            let following = extents |> List.filter (fun (s, _) -> s > line && onlyGapsBetween line s)
            match following with
            | [] -> Some { Line = line; Column = column; From = line + 1; To = line + 1; Rules = rules }
            | _ ->
                let start = following |> List.map fst |> List.min
                let stop = following |> List.filter (fst >> (=) start) |> List.map snd |> List.max
                Some { Line = line; Column = column; From = start; To = stop; Rules = rules })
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
let caseInsensitive (language: string) = language = "vb"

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
let attributeNameIn language (name: string) =
    let last = name.Split('.') |> Array.last
    if last.EndsWith ("Attribute", comparison language) && last.Length > 9 then last.Substring (0, last.Length - 9) else last

/// An attribute's name as written, without namespace or Attribute suffix.
let attributeName (name: string) = attributeNameIn "" name

/// Does an attribute name mark a test, to code in language, given the names that do?
let isTestAttribute (marks: Set<string>) language (name: string) = marks |> Set.exists (sameName language name)

/// The attributes that mark setup and teardown, which run around tests.
let fixtureAttributes =
    set [ "SetUp"; "TearDown"; "OneTimeSetUp"; "OneTimeTearDown"; "TestFixtureSetUp"; "TestFixtureTearDown"
          "TestInitialize"; "TestCleanup"; "ClassInitialize"; "ClassCleanup"; "AssemblyInitialize"; "AssemblyCleanup" ]

/// Does a test framework run a definition around tests without naming it, to code in language?
let isFixture language kind name (attributes: string list) =
    kind = "constructor"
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
let skipOf language (marks: Set<string>) (own: AttributeUse list) (outer: AttributeUse list) =
    let reason args = { Reason = positional args |> Option.filter (System.String.IsNullOrWhiteSpace >> not) }
    let ownSkip (name, args) =
        if isTestAttribute marks language name then
            setting language "Skip" args |> Option.filter (fun a -> a.Text <> "" && not a.IsNull) |> Option.map (fun a -> { Reason = Some a.Text })
        elif sameName language name "Ignore" || sameName language name "Explicit" then Some (reason args)
        else None
    let typeSkip (name, args) = if sameName language name "Ignore" then Some (reason args) else None
    match List.tryPick ownSkip own with
    | None -> List.tryPick typeSkip outer
    | skip -> skip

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

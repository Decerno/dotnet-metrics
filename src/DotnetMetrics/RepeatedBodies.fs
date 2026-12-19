/// Whole-body copies, however short or common, bar exact copies that only
/// read, write or return one name. Field renaming is an additional comparison
/// and never supplies seeds for statement runs.
module DotnetMetrics.RepeatedBodies

open System.Collections.Generic

/// Every nonempty body: a short copy or a forwarding call is still a copy.
let minTokens = 0

type Body =
    { Place: Place
      Container: string
      Language: string
      /// This, Me and the like: what its language names the object it reaches into by.
      SelfQualifiers: Set<string>
      Tokens: BodyToken array }

let private number (ids: Dictionary<string, int>) name =
    match ids.TryGetValue name with
    | true, i -> i
    | _ ->
        let i = ids.Count
        ids[name] <- i
        i

/// Keep the original key, including qualifiers, for exact copies and run
/// seeds. No token contains a NUL.
let private exactKey (body: Body) =
    let locals = Dictionary<string, int> ()
    body.Tokens
    |> Array.map (fun t -> if t.Local then "$" + string (number locals t.Text) else t.Text)
    |> String.concat "\u0000"

let private plumbing = set [ ";"; "="; "<-" ]

let private reaches = set [ "("; "["; "."; "?." ]

let private isName (text: string) = text <> "" && (System.Char.IsLetter text[0] || text[0] = '_' || text[0] = '@')

/// The tokens left once each self qualifier and its dot, such as this., is dropped.
let private unqualified (selfQualifiers: Set<string>) (tokens: BodyToken array) =
    let kept = ResizeArray<BodyToken> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        if i + 1 < tokens.Length && not tokens[i].Local && selfQualifiers.Contains tokens[i].Text && tokens[i + 1].Text = "." then i <- i + 2
        else
            kept.Add tokens[i]
            i <- i + 1
    kept.ToArray ()

/// A getter, setter or reset: one name other than a local read or returned,
/// or one assignment of a name, local or literal to a name, with no call,
/// member access or operator.
let private trivial (body: Body) =
    let language = body.Language
    let ts = unqualified body.SelfQualifiers body.Tokens
    // F# applies a name to what follows it; C# and VB call, index or reach
    // into it only with a bracket or a dot, and a property's accessors follow
    // each other with nothing between
    let used i =
        i + 1 < ts.Length
        && if language = "fsharp" then not (plumbing.Contains ts[i + 1].Text)
           else Set.contains ts[i + 1].Text reaches
    let plain i =
        let t = ts[i]
        if t.Local || isName t.Text && not t.Structure then not (used i)
        else t.Structure || plumbing.Contains t.Text
    let names = ts |> Array.filter (fun t -> not t.Local && not t.Structure && isName t.Text) |> Array.distinctBy _.Text
    let assignments = ts |> Array.filter (fun t -> t.Text = "=" || t.Text = "<-") |> Array.length
    assignments <= 1
    && names.Length >= 1
    && names.Length <= 1 + assignments
    && Seq.forall plain (seq { 0 .. ts.Length - 1 })

/// Only the current instance may qualify a marked field. Skip that prefix
/// here so clone windows and the original comparison see the source tokens.
let private fieldKey (body: Body) =
    let locals = Dictionary<string, int> ()
    let fields = Dictionary<string, int> ()
    let tokens = body.Tokens
    let normalized = ResizeArray<string> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        if i + 2 < tokens.Length && tokens[i + 1].Text = "." && tokens[i + 2].Field then
            i <- i + 2
        let t = tokens[i]
        let name = if body.Language = "vb" then t.Text.ToLowerInvariant () else t.Text
        normalized.Add (
            if t.Field then "#" + string (number fields name)
            elif t.LocalUse then "$" + string (number locals name)
            else name)
        i <- i + 1
    String.concat "\u0000" normalized, normalized.Count, List.ofSeq fields.Keys

let private group language count renamed sites =
    let places = sites |> Seq.distinct |> Seq.sortBy Clones.byPlace |> List.ofSeq
    if places.Length < 2 then None
    else Some { Language = language; TokenCount = count; FieldsRenamed = renamed; Definitions = places }

/// Each exact group, and whether its body is trivial.
let private exactGroups (bodies: Body seq) =
    bodies
    |> Seq.groupBy (fun b -> b.Language, exactKey b)
    |> Seq.choose (fun ((language, _), copies) ->
        let first = Seq.head copies
        group language first.Tokens.Length false (copies |> Seq.map _.Place) |> Option.map (fun g -> g, trivial first))
    |> Seq.toArray

let private fieldGroups minimum (existing: HashSet<Place>) (bodies: Body seq) =
    bodies
    |> Seq.filter (fun b -> Array.exists _.Field b.Tokens)
    |> Seq.choose (fun b ->
        let key, count, names = fieldKey b
        if count < minimum then None else Some ((b.Language, key, count), (b, names)))
    |> Seq.groupBy fst
    |> Seq.choose (fun ((language, _, count), copies) ->
        let sites = copies |> Seq.map snd
        let first, firstNames = Seq.head sites
        let renamed = sites |> Seq.exists (fun (_, names) -> names <> firstNames)
        // Within a type, this.x and x spell the same declaration. Join
        // otherwise unmatched spellings only there. Across types a single
        // tuple has no field variation and the original exact key applies.
        let spellingOnly =
            not renamed
            && (language = "vb" || sites |> Seq.exists (fun (b, _) -> b.Tokens.Length > count))
            && sites |> Seq.forall (fun (b, _) ->
                b.Place.Path = first.Place.Path && b.Container = first.Container && not (existing.Contains b.Place))
        if renamed || spellingOnly then
            group language count renamed (sites |> Seq.map (fun (b, _) -> b.Place))
        else None)

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens, both kinds ranked by the tokens repeated beyond the first
/// copy: those to report, then every exact group, the trivial too, which
/// still seed the statement run search.
let find minTokens (bodies: Body seq) : RepeatedBody list * RepeatedBody list =
    let minimum = max 1 minTokens
    let bodies = bodies |> Seq.filter (fun b -> b.Tokens.Length >= minimum) |> Seq.toArray
    let exact = exactGroups bodies
    let existing = HashSet<Place> (exact |> Seq.collect (fst >> _.Definitions))
    let rank (g: RepeatedBody) = -(int64 (g.Definitions.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Definitions.Head
    let reported = exact |> Seq.filter (snd >> not) |> Seq.map fst
    let groups = Seq.append reported (fieldGroups minimum existing bodies) |> Seq.sortBy rank |> List.ofSeq
    groups, (exact |> Seq.map fst |> Seq.sortBy rank |> List.ofSeq)

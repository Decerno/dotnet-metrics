/// Whole-body copies, however short or common, bar those that only read,
/// write or return one name. Field renaming is an additional comparison and
/// never supplies seeds for statement runs.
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

/// Fields and locals numbered apart, self qualifiers dropped.
let private fieldKey (body: Body) =
    let locals = Dictionary<string, int> ()
    let fields = Dictionary<string, int> ()
    let names = ResizeArray<string> ()
    let tokens = body.Tokens
    let normalized = ResizeArray<string> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        let t = tokens[i]
        match t.Role with
        | BodyRole.SelfQualifier -> i <- i + 1
        | BodyRole.Field ->
            if not (fields.ContainsKey t.Text) then names.Add t.Text
            normalized.Add ("#" + string (number fields t.Text))
        | BodyRole.Local -> normalized.Add ("$" + string (number locals t.Text))
        | _ -> normalized.Add t.Text
        i <- i + 1
    String.concat "\u0000" normalized, normalized.Count, List.ofSeq names

let private rank (g: RepeatedBody) = -(int64 (g.Definitions.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Definitions.Head

let private group language count kind sites =
    let places = sites |> Seq.distinct |> Seq.sortBy Clones.byPlace |> List.ofSeq
    if places.Length < 2 then None
    else Some { Language = language; TokenCount = count; Match = kind; Definitions = places }

/// Each exact group, and whether its body is trivial.
let private exactGroups (bodies: Body seq) =
    bodies
    |> Seq.groupBy (fun b -> b.Language, exactKey b)
    |> Seq.choose (fun ((language, _), copies) ->
        let first = Seq.head copies
        group language first.Tokens.Length Exact (copies |> Seq.map _.Place) |> Option.map (fun g -> g, trivial first))
    |> Seq.toArray

type private Site = { Body: Body; Names: string list; Exact: string }

/// Within one type, a body using a field another uses in a different slot
/// swaps or shifts fields: that is different code, not a renaming.
let private conflict a b =
    a.Body.Place.Path = b.Body.Place.Path && a.Body.Container = b.Body.Container && a.Names <> b.Names
    && a.Names |> List.indexed |> List.exists (fun (i, n) -> b.Names |> List.indexed |> List.exists (fun (j, m) -> m = n && i <> j))

let private clusters (sites: Site list) =
    sites
    |> List.sortBy (fun s -> Clones.byPlace s.Body.Place)
    |> List.fold
        (fun (found: Site list list) s ->
            match found |> List.tryFindIndex (List.forall (conflict s >> not)) with
            | Some i -> found |> List.updateAt i (found[i] @ [ s ])
            | None -> found @ [ [ s ] ])
        []

let private fieldGroups minimum (bodies: Body seq) =
    bodies
    |> Seq.filter (fun b -> b.Tokens |> Array.exists (fun t -> t.Role = BodyRole.Field) && not (trivial b))
    |> Seq.choose (fun b ->
        let key, count, names = fieldKey b
        if count < minimum then None else Some ((b.Language, key, count), { Body = b; Names = names; Exact = exactKey b }))
    |> Seq.groupBy fst
    |> Seq.collect (fun ((language, _, count), copies) ->
        copies
        |> Seq.map snd
        |> List.ofSeq
        |> clusters
        |> List.choose (fun sites ->
            let first = sites.Head
            if sites |> List.forall (fun s -> s.Exact = first.Exact) then None
            else
                let kind = if sites |> List.forall (fun s -> s.Names = first.Names) then QualifiersDiffer else FieldsRenamed
                group language count kind (sites |> List.map _.Body.Place)))
    |> Seq.toArray

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens, all kinds ranked by the tokens repeated beyond the first
/// copy: those to report, then every exact group, the trivial too, which
/// still seed the statement run search. An exact group within a
/// QualifiersDiffer group is reported as part of it.
let find minTokens (bodies: Body seq) : RepeatedBody list * RepeatedBody list =
    let minimum = max 1 minTokens
    let bodies = bodies |> Seq.filter (fun b -> b.Tokens.Length >= minimum) |> Seq.toArray
    let exact = exactGroups bodies
    let byField = fieldGroups minimum bodies
    let qualified = byField |> Array.filter (fun g -> g.Match = QualifiersDiffer) |> Array.map (fun g -> HashSet<Place> g.Definitions)
    let within (g: RepeatedBody) = qualified |> Array.exists (fun q -> g.Definitions |> List.forall q.Contains)
    let reported =
        exact
        |> Seq.filter (fun (g, isTrivial) -> not isTrivial && not (within g))
        |> Seq.map fst
    let groups = Seq.append reported byField |> Seq.sortBy rank |> List.ofSeq
    groups, (exact |> Seq.map fst |> Seq.sortBy rank |> List.ofSeq)

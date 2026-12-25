/// Whole-body copies, however short or common, bar those that only read,
/// write or return one name. Field renaming is an additional comparison and
/// never supplies seeds for statement runs.
module DotnetMetrics.RepeatedBodies

open System.Collections.Generic

/// Every nonempty body: a short copy or a forwarding call is still a copy.
let minTokens = 0

type Body =
    { Place: Place
      /// The type whose fields it reads, apart from any other in its file.
      Container: string
      Language: string
      /// This, Me and the like: what its language names the object it reaches into by.
      SelfQualifiers: Set<string>
      Tokens: BodyToken array }

let private number (ids: Dictionary<'name, int>) name =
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

let private isName (text: string) = text <> "" && (System.Char.IsLetter text[0] || text[0] = '_' || text[0] = '@' || text[0] = '`')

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

/// The tokens a self qualifier before a field leaves: the qualifier and its
/// dot dropped.
let private withoutSelves (tokens: BodyToken array) =
    let kept = ResizeArray<BodyToken> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        if tokens[i].Role = BodyRole.SelfQualifier then i <- i + 2
        else
            kept.Add tokens[i]
            i <- i + 1
    kept.ToArray ()

/// A getter, setter or reset: one name other than a local read or returned,
/// or one assignment of a name, local or literal to a name, with no call,
/// member access or operator.
let private trivial (body: Body) =
    let language = body.Language
    let ts = withoutSelves body.Tokens |> unqualified body.SelfQualifiers
    // F# assigns with <-: its = compares
    let plumbing = if language = "fsharp" then plumbing.Remove "=" else plumbing
    let compares (t: BodyToken) = t.Role = BodyRole.Comparison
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
        else t.Structure || plumbing.Contains t.Text && not (compares t)
    let names = ts |> Array.filter (fun t -> not t.Local && not t.Structure && isName t.Text) |> Array.distinctBy _.Text
    let assignments = ts |> Array.filter (fun t -> (t.Text = "=" || t.Text = "<-") && not (compares t)) |> Array.length
    assignments <= 1
    && names.Length >= 1
    && names.Length <= 1 + assignments
    && Seq.forall plain (seq { 0 .. ts.Length - 1 })

/// A name without the @ or double backticks that C# and F# may write it in.
let private bare (name: string) = name.TrimStart('@').Trim '`'

/// The key of tokens whose role prefixes names numbers each name of that
/// role by first use, and the names each role numbers, in that order.
let private numbered (prefixes: string array) (ts: BodyToken array) =
    let ids = prefixes |> Array.map (fun _ -> Dictionary<string, int> ())
    let names = prefixes |> Array.map (fun _ -> ResizeArray<string> ())
    let key =
        ts
        |> Array.map (fun t ->
            let role = int t.Role
            match prefixes[role] with
            | null -> t.Text
            | prefix ->
                let name = bare t.Text
                let known = ids[role].Count
                let i = number ids[role] name
                if i = known then names[role].Add name
                prefix + string i)
        |> String.concat "\u0000"
    key, names

/// Prefixes by role: Other, Local, Field, SelfQualifier, Comparison, Self.
let private fieldPrefixes = [| null; "$"; "#"; null; null; "this" |]

/// The key of copies to report. The original key takes a name for a local
/// wherever the body declares a local of that name; here it is one only where
/// it is bound, and a self identifier is another than a local of its name.
let private reportedKey (body: Body) =
    let locals = Dictionary<struct (bool * string), int> ()
    body.Tokens
    |> Array.map (fun t ->
        if not t.Local || t.Role = BodyRole.Field || t.Role = BodyRole.Other then t.Text
        else
            let self = t.Role = BodyRole.SelfQualifier || t.Role = BodyRole.Self
            "$" + string (number locals (struct (self, bare t.Text))))
    |> String.concat "\u0000"

/// Fields and locals numbered apart, with the field names in slot order.
let private fieldKey (body: Body) =
    let ts = withoutSelves body.Tokens
    let key, names = numbered fieldPrefixes ts
    key, ts.Length, List.ofSeq names[int BodyRole.Field]

let private rank (g: RepeatedBody) = -(int64 (g.Definitions.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Definitions.Head

let private group language count kind sites =
    let places = sites |> Seq.distinct |> Seq.sortBy Clones.byPlace |> List.ofSeq
    if places.Length < 2 then None
    else Some { Language = language; TokenCount = count; Match = kind; Definitions = places }

/// Each group of one key, and whether its body is trivial.
let private exactGroups key (bodies: Body seq) =
    bodies
    |> Seq.groupBy (fun b -> b.Language, key b)
    |> Seq.choose (fun ((language, _), copies) ->
        let first = Seq.head copies
        group language first.Tokens.Length Exact (copies |> Seq.map _.Place) |> Option.map (fun g -> g, Seq.forall trivial copies))
    |> Seq.toArray

/// A body, the fields it names in slot order, and what tells it from a plain
/// copy of it.
type private Site = { Body: Body; Names: string list; Variant: string }

/// Sites that can be one group, and which slot each type's bodies use a field in.
type private Cluster = { Sites: ResizeArray<Site>; Slots: Dictionary<struct (string * string * string), int> }

/// Adds copies, alike in type, fields and variant, to cluster, unless its
/// type's bodies there use one of its fields in a different slot: that swaps
/// or shifts fields, and is different code, not a renaming.
let private joins (cluster: Cluster) (copies: Site array) =
    let s = copies[0]
    let slots = s.Names |> List.mapi (fun slot name -> struct (s.Body.Place.Path, s.Body.Container, name), slot)
    let agrees =
        slots |> List.forall (fun (field, slot) ->
            match cluster.Slots.TryGetValue field with
            | true, known -> known = slot
            | _ -> true)
    if agrees then
        cluster.Sites.AddRange copies
        for field, slot in slots do cluster.Slots[field] <- slot
    agrees

let private emptyCluster () = { Sites = ResizeArray (); Slots = Dictionary () }

let private byPlace (s: Site) = Clones.byPlace s.Body.Place

/// The sites that join any cluster together, in order of the first of each.
let private alike (sites: Site seq) =
    sites
    |> Seq.groupBy (fun s -> s.Variant, s.Body.Place.Path, s.Body.Container, s.Names)
    |> Seq.map (snd >> Array.ofSeq)

/// The groups of sites of more than one variant, no site in two. Two variants
/// left out could not have been a group: a site takes partners of other
/// variants before copies of its own, which might rule those partners out.
let private clusters (sites: Site seq) =
    let differ (cluster: Cluster) = cluster.Sites |> Seq.exists (fun s -> s.Variant <> cluster.Sites[0].Variant)
    let found = ResizeArray<Cluster> ()
    for copies in sites |> Seq.sortBy byPlace |> alike do
        if not (found.Exists (fun c -> joins c copies)) then
            let cluster = emptyCluster ()
            joins cluster copies |> ignore
            found.Add cluster
    let grouped, single = found |> Seq.toArray |> Array.partition differ
    let left = single |> Seq.collect _.Sites |> Seq.groupBy _.Variant |> Seq.map (fun (variant, ss) -> variant, LinkedList<Site array> (alike ss)) |> Seq.toArray
    let regrouped =
        [ for variant, same in left do
              while same.Count > 0 do
                  let cluster = emptyCluster ()
                  joins cluster same.First.Value |> ignore
                  same.RemoveFirst ()
                  let take (from: LinkedList<Site array>) =
                      let mutable node = from.First
                      while not (isNull node) do
                          let next = node.Next
                          if joins cluster node.Value then from.Remove node
                          node <- next
                  for other, sites in left do if other <> variant then take sites
                  if differ cluster then
                      take same
                      cluster ]
    Seq.append grouped regrouped |> Seq.map (fun c -> c.Sites |> Seq.sortBy byPlace |> List.ofSeq) |> List.ofSeq

let private fieldGroups minimum (bodies: Body seq) =
    bodies
    |> Seq.filter (fun b -> b.Tokens |> Array.exists (fun t -> t.Role = BodyRole.Field) && not (trivial b))
    |> Seq.choose (fun b ->
        let key, count, names = fieldKey b
        if count < minimum then None else Some ((b.Language, key, count), { Body = b; Names = names; Variant = reportedKey b }))
    |> Seq.groupBy fst
    |> Seq.collect (fun ((language, _, count), copies) ->
        let sites = copies |> Seq.map snd |> List.ofSeq
        clusters sites
        |> List.choose (fun sites ->
            let kind = if sites |> List.exists (fun s -> s.Names <> sites.Head.Names) then FieldsRenamed else QualifiersDiffer
            group language count kind (sites |> List.map _.Body.Place)))
    |> Seq.toArray

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens, all kinds ranked by the tokens repeated beyond the first
/// copy: those to report, then every group exact by the original key, the
/// trivial too, which still seed the statement run search. An exact group within a group of the
/// same fields is reported as part of it.
let find minTokens (bodies: Body seq) : RepeatedBody list * RepeatedBody list =
    let minimum = max 1 minTokens
    let bodies = bodies |> Seq.filter (fun b -> b.Tokens.Length >= minimum) |> Seq.toArray
    let exact = exactGroups reportedKey bodies
    let byField = fieldGroups minimum bodies
    // no body is in two field groups
    let sameFields = Dictionary<Place, int> ()
    byField |> Array.iteri (fun i g -> if g.Match <> FieldsRenamed then for p in g.Definitions do sameFields[p] <- i)
    let within (g: RepeatedBody) =
        match sameFields.TryGetValue g.Definitions.Head with
        | true, i -> g.Definitions |> List.forall (fun p -> match sameFields.TryGetValue p with | true, j -> i = j | _ -> false)
        | _ -> false
    let reported =
        exact
        |> Seq.filter (fun (g, isTrivial) -> not isTrivial && not (within g))
        |> Seq.map fst
    let groups = Seq.append reported byField |> Seq.sortBy rank |> List.ofSeq
    groups, (exactGroups exactKey bodies |> Seq.map fst |> Seq.sortBy rank |> List.ofSeq)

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
      /// The types that declare each field it names, where that is known: one
      /// can be another than Container, or be declared in several files.
      DeclaredIn: Map<string, Set<string>>
      Language: SourceLanguage
      /// This, Me and the like: what its language names the object it reaches into by.
      SelfQualifiers: Set<string>
      Tokens: BodyToken array
      /// How the code first spells the names its tokens spell otherwise.
      Spellings: Map<string, string> }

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
    |> Array.map (fun t -> if t.IsWindowLocal then "$" + string (number locals t.Text) else t.Text)
    |> String.concat "\u0000"

let private plumbing = set [ ";"; "="; "<-" ]

let private reaches = set [ "("; "["; "."; "?." ]

let private isName (text: string) = text <> "" && (System.Char.IsLetter text[0] || text[0] = '_' || text[0] = '@' || text[0] = '`')

/// The tokens left once each self qualifier and its dot, such as this., is dropped.
let private unqualified (selfQualifiers: Set<string>) (tokens: BodyToken array) =
    let kept = ResizeArray<BodyToken> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        if i + 1 < tokens.Length && not tokens[i].IsWindowLocal && selfQualifiers.Contains tokens[i].Text && tokens[i + 1].Text = "." then i <- i + 2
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
    let plumbing = if language = SourceLanguage.FSharp then plumbing.Remove "=" else plumbing
    let compares (t: BodyToken) = t.Role = BodyRole.Comparison
    // F# applies a name to what follows it; C# and VB call, index or reach
    // into it only with a bracket or a dot, and a property's accessors follow
    // each other with nothing between
    let used i =
        i + 1 < ts.Length
        && if language = SourceLanguage.FSharp then not (plumbing.Contains ts[i + 1].Text)
           else Set.contains ts[i + 1].Text reaches
    let plain i =
        let t = ts[i]
        match t.Window with
        | WindowKind.Local -> not (used i)
        | WindowKind.Structure -> true
        | WindowKind.Content when isName t.Text -> not (used i)
        | WindowKind.Content -> plumbing.Contains t.Text && not (compares t)
        | _ -> invalidArg "body" "Unknown clone window token kind"
    let names = ts |> Array.filter (fun t -> t.IsContent && isName t.Text) |> Array.distinctBy _.Text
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

/// Prefixes by role: Other, Local, Field, SelfQualifier, Comparison, Self, Call, TypeName.
let private fieldPrefixes = [| null; "$"; "#"; null; null; "this"; null; null |]
let private parameterPrefixes = [| null; "$"; "#"; null; null; "this"; "@"; "^" |]

/// The key of copies to report. The original key takes a name for a local
/// wherever the body declares a local of that name; here it is one only where
/// it is bound, and a self identifier is another than a local of its name.
let private reportedKey (body: Body) =
    let locals = Dictionary<struct (bool * string), int> ()
    body.Tokens
    |> Array.map (fun t ->
        match t.Role with
        | BodyRole.Local
        | BodyRole.Self
        | BodyRole.SelfQualifier when t.IsWindowLocal -> "$" + string (number locals (struct (t.Role <> BodyRole.Local, bare t.Text)))
        | _ -> t.Text)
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
    let slots =
        s.Names
        |> List.mapi (fun slot name ->
            match s.Body.DeclaredIn.TryFind name with
            | Some owners -> [ for owner in owners -> struct ("", owner, name), slot ]
            | None -> [ struct (s.Body.Place.Path, s.Body.Container, name), slot ])
        |> List.concat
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

/// Each list ranked by the tokens repeated beyond the first copy.
type Found =
    { /// All kinds. An exact group within a group of the same fields is
      /// reported as part of it.
      Groups: RepeatedBody list
      /// Every group exact by the original key, the trivial too, to seed the
      /// statement run search.
      Seeds: RepeatedBody list }

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens.
let find minTokens (bodies: Body seq) : Found =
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
    { Groups = Seq.append reported byField |> Seq.sortBy rank |> List.ofSeq
      Seeds = exactGroups exactKey bodies |> Seq.map fst |> Seq.sortBy rank |> List.ofSeq }

let private slotted (t: BodyToken) = t.Role = BodyRole.Call || t.Role = BodyRole.TypeName

/// The fewest tokens a parameterized body has. The method that replaces such
/// copies takes the varying call or type as an argument, `Shared(s, x =>
/// x.Plant(s))` or `Shared<Acorn>()`, about ten tokens: a body under twice
/// that is about as long as the call replacing it.
let parameterizedMinTokens = 20

/// The tokens the parameterized comparison reads: self qualifiers dropped,
/// before fields as for fieldKey and before calls too, so that this.Run(a)
/// and Run(a) read alike. An F# member always names its self identifier, so
/// F# has no self qualifier: a bare call there is a function's, not the same
/// call.
let private parameterTokens (body: Body) =
    // VB's [Me] is a variable, though its text is Me's
    let isSelf (t: BodyToken) = not t.IsWindowLocal && t.Role = BodyRole.Other && body.SelfQualifiers.Contains t.Text
    let ts = withoutSelves body.Tokens
    let kept = ResizeArray<BodyToken> (ts.Length)
    let mutable i = 0
    while i < ts.Length do
        if i + 2 < ts.Length && ts[i + 2].Role = BodyRole.Call && ts[i + 1].Text = "." && isSelf ts[i] then i <- i + 2
        else
            kept.Add ts[i]
            i <- i + 1
    kept.ToArray ()

/// numbered's key as an Fnv hash, without the string: nearly every body
/// has a call or type, and few share their key with another.
let private hashOf (prefixes: string array) (ids: Dictionary<string, int> array) (ts: BodyToken array) =
    for d in ids do d.Clear ()
    let mutable h = Fnv.offset
    for t in ts do
        let role = int t.Role
        h <-
            match prefixes[role] with
            | null -> Fnv.text h t.Text
            | prefix ->
                let i = number ids[role] (bare t.Text)
                Fnv.step (Fnv.text h prefix) (int64 i)
        h <- Fnv.step h 0L
    h

/// Bodies alike once calls and type names are numbered too, each in slots of
/// its own. A group needs a call or type slot that varies, so that field-only
/// matches stay with repeated bodies. As in fieldGroups, bodies of
/// one type that swap or shift its fields are different code. Bodies are
/// grouped by hash, and those that share one by their keys, so a collision
/// parts them again. The longest bodies come first, however many copies a
/// shorter one has: the call that replaces a copy is about as long whatever
/// it replaces, so each copy of a long body saves more.
/// Leaving out bodies that only forward to one call is up to the caller.
let parameterizedGroups minTokens (bodies: Body seq) =
    let minimum = max 1 minTokens
    let ids = parameterPrefixes |> Array.map (fun _ -> Dictionary<string, int> ())
    let byHash = Dictionary<struct (SourceLanguage * int64 * int), ResizeArray<Body>> ()
    for b in bodies do
        if b.Tokens.Length >= minimum && Array.exists slotted b.Tokens then
            let ts = parameterTokens b
            if ts.Length >= minimum then
                let key = struct (b.Language, hashOf parameterPrefixes ids ts, ts.Length)
                match byHash.TryGetValue key with
                | true, same -> same.Add b
                | _ -> byHash[key] <- ResizeArray [ b ]
    let named (b: Body) (names: ResizeArray<string> array) (role: BodyRole) =
        names[int role] |> Seq.map (fun name -> b.Spellings |> Map.tryFind name |> Option.defaultValue name) |> List.ofSeq
    let site b =
        let key, names = numbered parameterPrefixes (parameterTokens b)
        let varying = Seq.concat [ names[int BodyRole.Call]; names[int BodyRole.TypeName] ] |> String.concat "\u0000"
        key, { Body = b; Names = List.ofSeq names[int BodyRole.Field]; Variant = varying }
    let instance (s: Site) =
        let _, names = numbered parameterPrefixes (parameterTokens s.Body)
        let named = named s.Body names
        { Definition = s.Body.Place; Calls = named BodyRole.Call; Types = named BodyRole.TypeName; Fields = named BodyRole.Field }
    [ for KeyValue (struct (language, _, count), same) in byHash do
          if same.Count >= 2 then
              for sites in same |> Seq.map site |> Seq.groupBy fst |> Seq.collect (snd >> Seq.map snd >> clusters) do
                  let instances = sites |> List.distinctBy _.Body.Place |> List.map instance
                  let varies slots names =
                      let keys site = names site |> List.map (Syntax.nameKey language)
                      if instances |> List.exists (fun i -> keys i <> keys instances.Head) then slots else Varying.None
                  { Language = language
                    TokenCount = count
                    Varies = varies Varying.Calls _.Calls ||| varies Varying.Types _.Types ||| varies Varying.Fields _.Fields
                    Instances = instances } ]
    |> List.sortBy (fun g -> -g.TokenCount, -g.Instances.Length, Clones.byPlace g.Instances.Head.Definition)

/// The repeated-body groups that are not all copies within one
/// parameterized group, which lists them already.
let outside (parameterized: ParameterizedBody list) (repeated: RepeatedBody list) =
    let groupOf = Dictionary<Place, int> ()
    parameterized |> List.iteri (fun i g -> for s in g.Instances do groupOf[s.Definition] <- i)
    let within (g: RepeatedBody) =
        match g.Definitions |> List.map (fun p -> match groupOf.TryGetValue p with | true, i -> i | _ -> -1) |> List.distinct with
        | [ i ] -> i >= 0
        | _ -> false
    repeated |> List.filter (within >> not)

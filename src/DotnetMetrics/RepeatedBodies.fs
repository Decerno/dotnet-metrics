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
      Tokens: BodyToken array
      /// How the code first spells the names its tokens spell otherwise.
      Spellings: Map<string, string> }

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

/// The tokens a self qualifier before a field leaves: the qualifier and its
/// dot dropped.
let private withoutSelves (tokens: BodyToken array) =
    let kept = ResizeArray<BodyToken> (tokens.Length)
    let mutable i = 0
    while i < tokens.Length do
        if tokens[i].Qualifies then i <- i + 2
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
                match ids[role].TryGetValue t.Text with
                | true, i -> prefix + string i
                | _ ->
                    let i = ids[role].Count
                    ids[role][t.Text] <- i
                    names[role].Add t.Text
                    prefix + string i)
        |> String.concat "\u0000"
    key, names

/// Prefixes by role: Other, Local, Field, SelfQualifier, Call, TypeName, SelfLocal.
let private fieldPrefixes = [| null; "$"; "#"; null; null; null; "$" |]
let private parameterPrefixes = [| null; "$"; "#"; null; "@"; "^"; "$" |]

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

/// Each exact group, and whether its body is trivial.
let private exactGroups (bodies: Body seq) =
    bodies
    |> Seq.groupBy (fun b -> b.Language, exactKey b)
    |> Seq.choose (fun ((language, _), copies) ->
        let first = Seq.head copies
        group language first.Tokens.Length Exact (copies |> Seq.map _.Place) |> Option.map (fun g -> g, trivial first))
    |> Seq.toArray

/// A body and what a comparison made of it: the fields it names, in slot
/// order, and what a group reports.
type private Site<'t> = { Body: Body; Names: string list; Read: 't }

/// Sites that can be one group, and which slot each type's bodies use a field in.
type private Cluster<'t> = { Sites: ResizeArray<Site<'t>>; Slots: Dictionary<struct (string * string * string), int> }

/// Within one type, a body using a field another uses in a different slot
/// swaps or shifts fields: that is different code, not a renaming, and
/// starts a cluster of its own.
let private clusters (sites: Site<'t> seq) =
    let found = ResizeArray<Cluster<'t>> ()
    for s in sites |> Seq.sortBy (fun s -> Clones.byPlace s.Body.Place) do
        let slots = s.Names |> List.mapi (fun slot name -> struct (s.Body.Place.Path, s.Body.Container, name), slot)
        let accepts cluster =
            slots |> List.forall (fun (field, slot) ->
                match cluster.Slots.TryGetValue field with
                | true, known -> known = slot
                | _ -> true)
        let cluster =
            match found |> Seq.tryFind accepts with
            | Some cluster -> cluster
            | None ->
                let cluster = { Sites = ResizeArray (); Slots = Dictionary () }
                found.Add cluster
                cluster
        cluster.Sites.Add s
        for field, slot in slots do cluster.Slots[field] <- slot
    found |> Seq.map (fun c -> List.ofSeq c.Sites) |> List.ofSeq

let private fieldGroups minimum (bodies: Body seq) =
    bodies
    |> Seq.filter (fun b -> b.Tokens |> Array.exists (fun t -> t.Role = BodyRole.Field) && not (trivial b))
    |> Seq.choose (fun b ->
        let key, count, names = fieldKey b
        if count < minimum then None else Some ((b.Language, key, count), { Body = b; Names = names; Read = exactKey b }))
    |> Seq.groupBy fst
    |> Seq.collect (fun ((language, _, count), copies) ->
        let sites = copies |> Seq.map snd |> List.ofSeq
        let alike (sites: Site<string> list) = sites |> List.forall (fun s -> s.Read = sites.Head.Read)
        (if alike sites then [] else clusters sites)
        |> List.choose (fun sites ->
            let first = sites.Head
            if alike sites then None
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

let private slotted (t: BodyToken) = t.Role = BodyRole.Call || t.Role = BodyRole.TypeName

/// The fewest tokens a parameterized body has. The method that replaces such
/// copies takes the varying call or type as an argument, `Shared(s, x =>
/// x.Plant(s))` or `Shared<Acorn>()`, about ten tokens: a body under twice
/// that is about as long as the call replacing it.
let parameterizedMinTokens = 20

let private forwarding = set [ "."; "?."; "("; ")"; ","; "<"; ">"; ";" ]

let private isLiteral (text: string) = text <> "" && (System.Char.IsDigit text[0] || text[0] = '"' || text[0] = '\'')

/// One call that passes on what it is given: names, member reads and
/// literals, around a single call and nothing else, as `_bed.Plant(s)` or
/// F#'s `Some x`.
let private forwards (ts: BodyToken array) =
    (ts |> Array.filter (fun t -> t.Role = BodyRole.Call)).Length = 1
    && ts |> Array.forall (fun t ->
        t.Role <> BodyRole.Other || forwarding.Contains t.Text || isLiteral t.Text || (isName t.Text && t.Text <> "new"))

/// The tokens the parameterized comparison reads: self qualifiers dropped,
/// before fields as for fieldKey and before calls too, so that this.Run(a)
/// and Run(a) read alike. An F# member always names its self identifier, so
/// F# has no self qualifier: a bare call there is a function's, not the same
/// call.
let private parameterTokens (body: Body) =
    let selves = body.SelfQualifiers
    let ts = withoutSelves body.Tokens
    let kept = ResizeArray<BodyToken> (ts.Length)
    let mutable i = 0
    while i < ts.Length do
        if i + 2 < ts.Length && ts[i + 2].Role = BodyRole.Call && ts[i + 1].Text = "." && selves.Contains ts[i].Text then i <- i + 2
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
                let seen = ids[role]
                let i =
                    match seen.TryGetValue t.Text with
                    | true, i -> i
                    | _ ->
                        seen[t.Text] <- seen.Count
                        seen.Count - 1
                Fnv.step (Fnv.text h prefix) (int64 i)
        h <- Fnv.step h 0L
    h

/// Bodies alike once calls and type names are numbered too, each in slots of
/// its own. A group needs a call or type slot that varies, so that field-only
/// matches stay with repeated bodies. A body that only forwards to one call
/// stays out at any length: its arguments make it long, and a method taking
/// the call as well would need them all again. As in fieldGroups, bodies of
/// one type that swap or shift its fields are different code. Bodies are
/// grouped by hash, and those that share one by their keys, so a collision
/// parts them again.
let parameterizedGroups minTokens (bodies: Body seq) =
    let minimum = max 1 minTokens
    let shares (ts: BodyToken array) = ts.Length >= minimum && not (forwards ts)
    let ids = parameterPrefixes |> Array.map (fun _ -> Dictionary<string, int> ())
    let byHash = Dictionary<struct (string * int64 * int), ResizeArray<Body>> ()
    for b in bodies do
        if b.Tokens.Length >= minimum && Array.exists slotted b.Tokens then
            let ts = parameterTokens b
            if shares ts then
                let key = struct (b.Language, hashOf parameterPrefixes ids ts, ts.Length)
                match byHash.TryGetValue key with
                | true, same -> same.Add b
                | _ -> byHash[key] <- ResizeArray [ b ]
    let instance (b: Body) =
        let key, names = numbered parameterPrefixes (parameterTokens b)
        let spelled name = b.Spellings |> Map.tryFind name |> Option.defaultValue name
        let named (role: BodyRole) = names[int role] |> Seq.map spelled |> List.ofSeq
        let read = { Definition = b.Place; Calls = named BodyRole.Call; Types = named BodyRole.TypeName; Fields = named BodyRole.Field }
        key, { Body = b; Names = List.ofSeq names[int BodyRole.Field]; Read = read }
    [ for KeyValue (struct (language, _, count), same) in byHash do
          if same.Count >= 2 then
              for sites in same |> Seq.map instance |> Seq.groupBy fst |> Seq.collect (snd >> Seq.map snd >> clusters) do
                  let sites = sites |> List.map _.Read |> List.distinctBy _.Definition
                  let first = sites.Head
                  let varies slots names =
                      let keys site = names site |> List.map (Syntax.nameKey language)
                      let baseline = keys first
                      if sites.Tail |> List.exists (fun s -> keys s <> baseline) then slots else Varying.None
                  let varying = varies Varying.Calls _.Calls ||| varies Varying.Types _.Types ||| varies Varying.Fields _.Fields
                  if varying &&& (Varying.Calls ||| Varying.Types) <> Varying.None then
                      { Language = language; TokenCount = count; Varies = varying; Instances = sites } ]
    |> List.sortBy (fun g -> -(int64 (g.Instances.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Instances.Head.Definition)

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

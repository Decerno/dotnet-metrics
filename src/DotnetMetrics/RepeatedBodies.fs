/// Definitions whose whole bodies are the same once locals are numbered by
/// first appearance and strings blanked, however common the body: a copy
/// too short for a clone window, or one the clone filters leave out. Bodies
/// that only read, write or return one name aren't reported.
module DotnetMetrics.RepeatedBodies

open System.Collections.Generic

/// Every nonempty body: a short copy or a forwarding call is still a copy.
let minTokens = 0

type Body =
    { Place: Place
      Language: string
      /// This, Me and the like: what its language names the object it reaches into by.
      SelfQualifiers: Set<string>
      Tokens: BodyToken array }

/// One string per body; no token holds a NUL.
let private normalized (tokens: BodyToken array) =
    let ids = Dictionary<string, int> ()
    let local name =
        match ids.TryGetValue name with
        | true, i -> i
        | _ ->
            ids[name] <- ids.Count
            ids.Count - 1
    tokens
    |> Array.map (fun t -> if t.Local then $"${local t.Text}" else t.Text)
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

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens, the most tokens repeated first: those to report, then
/// all of them, the trivial too, which still seed the statement run search.
let find minTokens (bodies: Body seq) : RepeatedBody list * RepeatedBody list =
    let all =
        bodies
        |> Seq.filter (fun u -> u.Tokens.Length >= max 1 minTokens)
        |> Seq.groupBy (fun u -> u.Language, normalized u.Tokens)
        |> Seq.choose (fun ((language, _), group) ->
            let places = group |> Seq.map _.Place |> Seq.distinct |> Seq.sortBy Clones.byPlace |> List.ofSeq
            if places.Length < 2 then None
            else
                let first = Seq.head group
                Some ({ Language = language; TokenCount = first.Tokens.Length; Definitions = places }, trivial first))
        |> Seq.sortBy (fun (g, _) -> -(int64 (g.Definitions.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Definitions.Head)
        |> List.ofSeq
    (all |> List.filter (snd >> not) |> List.map fst), List.map fst all

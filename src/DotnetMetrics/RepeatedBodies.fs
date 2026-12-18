/// Definitions whose whole bodies are the same once locals are numbered by
/// first appearance and strings blanked, however common the body: a copy
/// too short for a clone window, or one the clone filters leave out.
module DotnetMetrics.RepeatedBodies

open System.Collections.Generic

/// Every nonempty body: a short copy, a getter or a forwarding call, is
/// still a copy.
let minTokens = 0

type Unit = { Place: Place; Language: string; Tokens: BodyToken array }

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

/// Groups of two or more definitions of one language sharing a body of at
/// least minTokens, the most tokens repeated first.
let find minTokens (units: Unit seq) : RepeatedBody list =
    units
    |> Seq.filter (fun u -> u.Tokens.Length >= max 1 minTokens)
    |> Seq.groupBy (fun u -> u.Language, normalized u.Tokens)
    |> Seq.choose (fun ((language, _), group) ->
        let places = group |> Seq.map _.Place |> Seq.distinct |> Seq.sortBy Clones.byPlace |> List.ofSeq
        if places.Length < 2 then None
        else Some { Language = language; TokenCount = (Seq.head group).Tokens.Length; Definitions = places })
    |> Seq.sortBy (fun g -> -(int64 (g.Definitions.Length - 1) * int64 g.TokenCount), Clones.byPlace g.Definitions.Head)
    |> List.ofSeq

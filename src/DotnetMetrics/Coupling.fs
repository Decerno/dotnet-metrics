/// Architecture coupling. Efferent coupling Ce is what a file depends on,
/// afferent Ca what depends on it; instability is Ce / (Ce + Ca).
module DotnetMetrics.Coupling

let private grouped key value (edges: (string * string) seq) =
    edges
    |> Seq.groupBy key
    |> Seq.map (fun (k, es) -> k, es |> Seq.map value |> Set.ofSeq)
    |> Map.ofSeq

let efferent edges = grouped fst snd edges
let afferent edges = grouped snd fst edges

let instability ce ca =
    let total = ce + ca
    if total > 0 then float ce / float total else 0.0

[<RequireQualifiedAccess>]
type Stability =
    | Isolated
    | Stable
    | Neutral
    | Unstable

    member stability.Label =
        match stability with
        | Stability.Isolated -> "isolated"
        | Stability.Stable -> "stable"
        | Stability.Neutral -> "neutral"
        | Stability.Unstable -> "unstable"

let band i =
    if i <= 0.3 then Stability.Stable
    elif i > 0.7 then Stability.Unstable
    else Stability.Neutral

/// Only a file with neighbours has an instability ratio.
type Counts =
    private { Outgoing: int; Incoming: int }

    member c.Efferent = c.Outgoing
    member c.Afferent = c.Incoming
    member c.Instability =
        if c.Outgoing + c.Incoming = 0 then None
        else Some (instability c.Outgoing c.Incoming)
    member c.Band =
        match c.Instability with
        | None -> Stability.Isolated
        | Some i -> band i

/// Index both directions once for the whole project.
let byPath edges =
    let outgoing, incoming = efferent edges, afferent edges
    let count index path = Map.tryFind path index |> Option.map Set.count |> Option.defaultValue 0
    fun path -> { Outgoing = count outgoing path; Incoming = count incoming path }

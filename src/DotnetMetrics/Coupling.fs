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

let band i =
    if i <= 0.3 then "stable"
    elif i > 0.7 then "unstable"
    else "neutral"

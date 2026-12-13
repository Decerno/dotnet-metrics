/// Unusual changes and unusual files, after Torres, Baltes, Treude and Wagner,
/// Information-theoretic detection of unusual source code changes (2025).
///
/// Source is read as a stream of words, identifiers split at case changes and
/// at anything that isn't a letter; a file's entropy is the Shannon entropy of
/// their frequencies. A commit whose entropy change is more than z standard
/// deviations from the mean of every change before it is unusual. A file's
/// surprisal is how many bits each of its words takes, on average, under the
/// word distribution of the rest of the project.
module DotnetMetrics.Entropy

open System.Text.RegularExpressions

/// How many changes come before one gets a score.
let minHistory = 10

/// The paper's cut-off.
let zLimit = 3.0

/// How many words a file needs for a surprisal.
let minWords = 50

let private wordPattern = Regex ("[A-Z]+(?![a-z])|[A-Z]?[a-z]+", RegexOptions.Compiled)

let words (source: string) =
    wordPattern.Matches source |> Seq.map (fun m -> m.Value.ToLowerInvariant ()) |> List.ofSeq

let private log2 (x: float) = log x / log 2.0

let ofCounts (counts: int seq) =
    let counts = List.ofSeq counts
    let n = List.sum counts
    if n = 0 then 0.0
    else
        -(counts |> List.sumBy (fun k -> let p = float k / float n in p * log2 p))

let entropy (ws: string seq) = ws |> Seq.countBy id |> Seq.map snd |> ofCounts

let sourceEntropy source = entropy (words source)

let private fileSurprisal (total: Map<string, int>) nAll v (c: Map<string, int>) =
    let n = c |> Map.values |> Seq.sum
    if n < minWords then None
    else
        let bits =
            c
            |> Seq.sumBy (fun (KeyValue (w, k)) ->
                let elsewhere = float (Map.find w total - k)
                float k * -(log2 ((1.0 + elsewhere) / float (nAll - n + v))))
        Some (bits / float n)

/// Each file's surprisal against the other files; None under minWords.
let surprisals (counts: Map<string, int> list) =
    let total =
        counts |> List.fold (fun acc c -> c |> Map.fold (fun m w k -> Map.change w (fun o -> Some (defaultArg o 0 + k)) m) acc) Map.empty
    let nAll = total |> Map.values |> Seq.sum
    let v = Map.count total
    counts |> List.map (fileSurprisal total nAll v)

/// Each value's z-score against all present values; None for an absent one, and
/// for all with fewer than minHistory or no spread.
let spreadZScores (xs: float option list) =
    let present = List.choose id xs
    let n = List.length present
    if n = 0 then List.map (fun _ -> None) xs
    else
        let mean = List.average present
        let sd = sqrt (present |> List.averageBy (fun x -> (x - mean) ** 2.0))
        xs |> List.map (Option.bind (fun x -> if n >= minHistory && sd > 0.0 then Some ((x - mean) / sd) else None))

/// The files of one group, test code or not, more than limit deviations
/// above the group's mean surprisal.
let unusualFiles test (files: (string * float option * int) list) limit : UnusualFile list =
    List.zip files (spreadZScores (files |> List.map (fun (_, s, _) -> s)))
    |> List.choose (fun ((path, s, w), z) ->
        match s, z with
        | Some s, Some z when z > limit -> Some { Path = path; Surprisal = s; Words = w; Z = z; Test = test }
        | _ -> None)
    |> List.sortBy (fun f -> -f.Z)

/// Each change's z-score against the changes before it (Welford's running mean
/// and spread), or None with too little history or no spread.
let zScores (deltas: float list) =
    let score n mean m2 x =
        let sd = if n > 0 then sqrt (m2 / float n) else 0.0
        if n >= minHistory && sd > 0.0 then Some ((x - mean) / sd) else None
    deltas
    |> List.mapFold
        (fun (n, mean, m2) x ->
            let n' = n + 1
            let d = x - mean
            let mean' = mean + d / float n'
            score n mean m2 x, (n', mean', m2 + d * (x - mean')))
        (0, 0.0, 0.0)
    |> fst

let unusual z limit =
    match z with
    | Some z -> abs z > limit
    | None -> false

/// The commits whose delta is more than limit deviations from those before
/// them, oldest first in, most unusual first out.
let unusualChanges (commits: Commit list) limit =
    List.zip commits (zScores (commits |> List.map _.Delta))
    |> List.map (fun (c, z) -> { c with Z = z })
    |> List.filter (fun c -> unusual c.Z limit)
    |> List.sortBy (fun c -> -(abs (Option.defaultValue 0.0 c.Z)))

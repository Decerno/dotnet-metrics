/// Tests that read alike, after Viggiato et al., Identifying similar test
/// cases that are specified in natural language (2021): TF-IDF vectors over
/// each test's words, compared by cosine.
///
/// A test's words come from its text, with those of its name and assertions
/// counted once more, since they state what it checks. Identifiers split at
/// case changes, underscores and digits. A word more than half the tests use
/// says nothing about a pair and is dropped; the rest weigh tf ln(N / df).
///
/// Pairs are found without comparing every two tests, by prefix filtering
/// after Bayardo, Ma and Srikant, Scaling up all pairs similarity search
/// (2007): a pair can reach the threshold only if it shares one of the rarest
/// words of either test, so only those words are looked up.
module DotnetMetrics.TestSimilarity

open System.Collections.Generic
open System.Text.RegularExpressions
open FSharpPlus

let minSimilarity = 0.6
let maxNeighbours = 10

let private wordPattern = Regex ("[A-Z]+(?![a-z])|[A-Z]?[a-z]+|[0-9]+", RegexOptions.Compiled)

let words (text: string) = [ for m in wordPattern.Matches text -> m.Value.ToLowerInvariant () ]

let private terms (c: TestCase) =
    let name = c.Place.Name
    words (name.Substring (name.LastIndexOf '.' + 1)) @ (c.Assertions >>= words) @ words c.Source

/// A unit-length TF-IDF vector: word ids rising, each with its weight.
[<Struct>]
type private Vector = { Words: int array; Weights: float array }

/// Each doc's words as ids that rise in ordinal order, as a Map orders words,
/// and how many words there are.
let private numbered (docs: string list seq) =
    let ids = Dictionary<string, int> ()
    let docs = docs |> Seq.map (List.map (fun w -> match ids.TryGetValue w with | true, i -> i | _ -> ids.Add (w, ids.Count); ids.Count - 1) >> Array.ofList) |> Array.ofSeq
    let rank = Array.zeroCreate ids.Count
    ids |> Seq.sortWith (fun a b -> System.String.CompareOrdinal (a.Key, b.Key)) |> Seq.iteri (fun r (KeyValue (_, i)) -> rank[i] <- r)
    docs |> Array.map (Array.map (fun i -> rank[i])), ids.Count

/// Unit-length TF-IDF vectors, the weights normed in the order words first occur.
let private vectors (docs: int array array) wordCount =
    let n = float docs.Length
    let df = Array.zeroCreate wordCount
    let lastDoc = Array.create wordCount -1
    docs |> Array.iteri (fun d ws -> for w in ws do if lastDoc[w] <> d then lastDoc[w] <- d; df[w] <- df[w] + 1)
    let informative w = 2.0 * float df[w] <= n
    docs
    |> Array.map (fun ws ->
        let weights = ws |> Array.filter informative |> Array.countBy id |> Array.map (fun (w, tf) -> w, float tf * log (n / float df[w]))
        let norm = sqrt (weights |> Array.sumBy (fun (_, x) -> x * x))
        if norm = 0.0 then { Words = [||]; Weights = [||] }
        else
            let sorted = weights |> Array.sortBy fst
            { Words = sorted |> Array.map fst; Weights = sorted |> Array.map (fun (_, x) -> x / norm) })

/// Summed over shared words in rising order, as over a Map.
let private cosine (a: Vector) (b: Vector) =
    let mutable i = 0
    let mutable j = 0
    let mutable sum = 0.0
    while i < a.Words.Length && j < b.Words.Length do
        if a.Words[i] = b.Words[j] then
            sum <- sum + a.Weights[i] * b.Weights[j]
            i <- i + 1
            j <- j + 1
        elif a.Words[i] < b.Words[j] then i <- i + 1
        else j <- j + 1
    sum

/// The words of a unit vector to look pairs up by: its rarest, up to where
/// the weight of the rest falls under minSim. A test sharing none of them has
/// a cosine under minSim with it, since the rest alone is shorter than minSim.
let private probed (df: int -> int) minSim (v: Vector) =
    let rarestFirst = Array.init v.Words.Length id |> Array.sortBy (fun k -> df v.Words[k], v.Words[k])
    let rest = Array.zeroCreate (rarestFirst.Length + 1)
    for k in rarestFirst.Length - 1 .. -1 .. 0 do
        let x = v.Weights[rarestFirst[k]]
        rest[k] <- rest[k + 1] + x * x
    let mutable taken = 0
    while taken < rarestFirst.Length && (taken = 0 || sqrt rest[taken] >= minSim) do
        taken <- taken + 1
    rarestFirst[.. taken - 1] |> Array.map (fun k -> v.Words[k])

/// The maxN closest others of one test, closest first, then by index.
type private Closest (maxN: int) =
    let kept = List<struct (float * int)> ()
    member _.Offer (s: float, other: int) =
        let before (struct (s', o')) = s' > s || s' = s && o' < other
        let mutable at = kept.Count
        while at > 0 && not (before kept[at - 1]) do
            at <- at - 1
        if at < maxN then
            kept.Insert (at, struct (s, other))
            if kept.Count > maxN then kept.RemoveAt maxN
    member _.Kept = kept

/// The pairs of cases at or over minSim, each among the maxN closest to one of
/// its tests, closest first. Cases come ordered by id, and a pair's A comes
/// first. Only each test's maxN closest are kept while scoring, since a pair
/// closer to neither of its tests is left out.
let pairs minSim maxN (cases: TestCase list) : SimilarTests list =
    let cs = Array.ofList cases
    let docs, wordCount = cs |> Seq.map terms |> numbered
    let vs = vectors docs wordCount
    let postings = Array.init wordCount (fun _ -> List<int> ())
    vs |> Array.iteri (fun i v -> for w in v.Words do postings[w].Add i)
    // Closest keeps the same tests whatever order they are offered in, so
    // chunks of tests are scored apart and their closest merged
    let scoreChunk (first, last) =
        let closest = Dictionary<int, Closest> ()
        let offer k (s, other) =
            match closest.TryGetValue k with
            | true, c -> c.Offer (s, other)
            | _ ->
                let c = Closest (max maxN 0)
                closest.Add (k, c)
                c.Offer (s, other)
        let proposedBy = Array.create vs.Length -1
        for i in first .. last do
            for w in probed (fun w -> postings[w].Count) minSim vs[i] do
                for j in postings[w] do
                    if j > i && proposedBy[j] <> i then
                        proposedBy[j] <- i
                        let s = cosine vs[i] vs[j]
                        if s >= minSim then
                            offer i (s, j)
                            offer j (s, i)
        closest
    let chunk = max 1 (vs.Length / (8 * System.Environment.ProcessorCount) + 1)
    let closest = Dictionary<int, Closest> ()
    for part in [| for first in 0 .. chunk .. vs.Length - 1 -> first, min (vs.Length - 1) (first + chunk - 1) |] |> Array.Parallel.map scoreChunk do
        for KeyValue (k, c) in part do
            match closest.TryGetValue k with
            | true, into -> for struct (s, other) in c.Kept do into.Offer (s, other)
            | _ -> closest.Add (k, c)
    let kept = HashSet<struct (int * int)> ()
    [ for i in 0 .. vs.Length - 1 do
          match closest.TryGetValue i with
          | true, c ->
              for struct (s, j) in c.Kept do
                  if kept.Add (struct (min i j, max i j)) then yield min i j, max i j, s
          | _ -> () ]
    |> List.sortBy (fun (a, b, s) -> -s, a, b)
    |> List.map (fun (a, b, s) -> { Similarity = s; A = cs[a]; B = cs[b] })

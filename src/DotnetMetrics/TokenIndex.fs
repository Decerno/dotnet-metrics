/// SourcererCC-style candidate retrieval [46]. A token counts as many times
/// as it occurs in both definitions, regardless of order.
module DotnetMetrics.TokenIndex

/// Put rare tokens first so even a short prefix tends to have few postings.
let private ranks (tokens: string list array) =
    tokens
    |> Seq.collect id
    |> Seq.countBy id
    |> Seq.sortBy (fun (token, count) -> count, token)
    |> Seq.mapi (fun rank (token, _) -> token, rank)
    |> dict

// Find the smallest count whose share meets the cutoff. Rounding the product
// up directly would require 15 tokens for 0.14 of 100.
let private required minOverlap length =
    let n = int (minOverlap * float length)
    if float n / float length < minOverlap then n + 1 else n

/// Merge from the first shared token until enough have matched or one side
/// has too few left. Advancing both on a match counts each occurrence once.
let private overlaps (a: int array) startA (b: int array) startB needed =
    let mutable i = startA
    let mutable j = startB
    let mutable left = needed
    while left > 0 && a.Length - i >= left && b.Length - j >= left do
        if a[i] = b[j] then
            left <- left - 1
            i <- i + 1
            j <- j + 1
        elif a[i] < b[j] then i <- i + 1
        else j <- j + 1
    left = 0

[<Struct>]
type private Posting = { Index: int; Position: int }

let private indexedPairs minOverlap tokens =
    let rank = ranks tokens
    let bags =
        tokens
        |> Array.map (fun ts ->
            let bag = [| for t in ts -> rank[t] |]
            Array.sortInPlace bag
            bag)
    let postings = Array.init rank.Count (fun _ -> ResizeArray<Posting> ())
    let seen = Array.create bags.Length -1
    let found = ResizeArray<int * int> ()
    // Visit shortest first. Each posting list is then in length order and
    // the current bag sets the required overlap for every earlier bag.
    let order = Array.init bags.Length id |> Array.sortBy (fun i -> bags[i].Length)
    for i in order do
        let bag = bags[i]
        if bag.Length > 0 then
            let need = required minOverlap bag.Length
            // A qualifying pair's first shared token must be in both prefixes.
            // After either prefix there are fewer than 'need' tokens left.
            for pos in 0 .. bag.Length - need do
                if pos = 0 || bag[pos] <> bag[pos - 1] then
                    let hits = postings[bag[pos]]
                    let mutable p = hits.Count - 1
                    while p >= 0 && bags[hits[p].Index].Length >= need do
                        let hit = hits[p]
                        let j = hit.Index
                        if seen[j] <> i then
                            seen[j] <- i
                            if overlaps bag pos bags[j] hit.Position need then
                                found.Add (min i j, max i j)
                        p <- p - 1
                    hits.Add { Index = i; Position = pos }
    found.ToArray ()

/// Each pair i < j of nonempty bags sharing at least minOverlap of the
/// larger bag. At zero even disjoint bags qualify.
let similarPairs (minOverlap: float) (tokens: string list array) =
    if minOverlap <= 0.0 then
        [| for i in 0 .. tokens.Length - 1 do
               if not tokens[i].IsEmpty then
                   for j in i + 1 .. tokens.Length - 1 do
                       if not tokens[j].IsEmpty then yield i, j |]
    elif minOverlap <= 1.0 then indexedPairs minOverlap tokens
    else [||]

/// Longest common subsequence as a fraction of the longer definition.
/// Any alignment with 'need' matches skips at most length - need tokens
/// on each side. Only keep that band of the previous row.
let orderedOverlap minimum (a: string array) (b: string array) =
    let length = max a.Length b.Length
    let need = required minimum length
    if length = 0 || need > min a.Length b.Length then None
    else
        let row = Array.zeroCreate (b.Length + 1)
        let mutable i = 0
        let mutable possible = true
        while possible && i < a.Length do
            i <- i + 1
            let first = max 1 (i - (a.Length - need))
            let last = min b.Length (i + (b.Length - need))
            let mutable diagonal = row[first - 1]
            row[first - 1] <- 0
            for j in first .. last do
                let above = row[j]
                row[j] <-
                    if a[i - 1] = b[j - 1] then diagonal + 1
                    else max above row[j - 1]
                diagonal <- above
            possible <- row[last] + (a.Length - i) >= need
        if possible then Some (float row[b.Length] / float length) else None

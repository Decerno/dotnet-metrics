/// Which pairs of token streams are worth comparing closely: a one-permutation
/// MinHash estimate of how many token trigrams two share, confirmed by the exact
/// share from sorted arrays of trigram hashes before anything is compressed.
module DotnetMetrics.MinHash

open System

let private signatureSize = 32
let private emptyBucket = Int64.MaxValue

/// The tokens' hash, each one ended by a unit separator.
let private hashTokens (tokens: string array) start count =
    let mutable h = Fnv.offset
    for i in start .. start + count - 1 do
        h <- Fnv.step (Fnv.text h tokens[i]) 0x1FL
    h

let private mix (h: int64) =
    let x = (h ^^^ 2654435761L) * -7046029254386353131L
    let x = x ^^^ int64 (uint64 x >>> 29)
    let x = x * -4658895280553007687L
    x ^^^ int64 (uint64 x >>> 32)

let private trigramHashes (tokens: string list) =
    let a = Array.ofList tokens
    if a.Length < 3 then [||] else Array.init (a.Length - 2) (fun i -> hashTokens a i 3)

let private signatureOf hashes =
    let signature = Array.create signatureSize emptyBucket
    for g in hashes do
        let m = mix g
        let k = int (m &&& int64 (signatureSize - 1))
        if m < signature[k] then signature[k] <- m
    signature

let signature tokens = signatureOf (trigramHashes tokens)

/// The share of buckets two signatures agree on, of those not empty in both.
let sharedEstimate (a: int64 array) (b: int64 array) =
    let mutable same = 0
    let mutable empty = 0
    for k in 0 .. signatureSize - 1 do
        if a[k] = b[k] then
            if a[k] = emptyBucket then empty <- empty + 1 else same <- same + 1
    if empty = signatureSize then 0.0 else float same / float (signatureSize - empty)

let private distinctSorted hashes = hashes |> Array.distinct |> Array.sort

let trigrams tokens = distinctSorted (trigramHashes tokens)

/// signature and trigrams, hashing the tokens once.
let signatureAndTrigrams tokens =
    let hashes = trigramHashes tokens
    signatureOf hashes, distinctSorted hashes

/// The exact Jaccard similarity of two sorted hash arrays.
let shared (a: int64 array) (b: int64 array) =
    let mutable i = 0
    let mutable j = 0
    let mutable same = 0
    while i < a.Length && j < b.Length do
        if a[i] = b[j] then
            same <- same + 1
            i <- i + 1
            j <- j + 1
        elif a[i] < b[j] then i <- i + 1
        else j <- j + 1
    let total = a.Length + b.Length
    if total = 0 then 0.0 else float same / float (total - same)

type Candidate<'T> =
    { Item: 'T
      Size: int
      Signature: int64 array
      Trigrams: int64 array }

/// A candidate's value in one signature bucket.
[<Struct>]
type private Holder = { Bucket: int; Value: int64; Index: int }

let private byBucketValueIndex (a: Holder) (b: Holder) =
    let c = a.Bucket.CompareTo b.Bucket
    if c <> 0 then c
    else
        let c = a.Value.CompareTo b.Value
        if c <> 0 then c else a.Index.CompareTo b.Index

/// The pairs whose sizes are within maxGap of the larger, as a share of it, and
/// that share at least minShared trigrams, by estimate and then exactly, in
/// the order of a size-sorted sweep. With minShared above 0 the estimate needs
/// one non-empty bucket in common, so only candidates that share a bucket's
/// value are looked at.
let similarPairs (sortKey: Candidate<'T> -> 'K) maxGap minShared (candidates: Candidate<'T> seq) =
    let cs = candidates |> Seq.sortBy (fun c -> c.Size, sortKey c) |> Array.ofSeq
    let inBand i j = float (cs[j].Size - cs[i].Size) <= maxGap * float cs[j].Size
    let similar i j =
        sharedEstimate cs[i].Signature cs[j].Signature >= minShared
        && shared cs[i].Trigrams cs[j].Trigrams >= minShared
    let sweep i =
        let found = ResizeArray ()
        let mutable j = i + 1
        while j < cs.Length && inBand i j do
            if similar i j then found.Add j
            j <- j + 1
        found.ToArray ()
    // marks[j] = i once row i has taken j, so no row takes a neighbour twice
    use marks = new Threading.ThreadLocal<int array> (fun () -> Array.create cs.Length -1)
    let byBucket () =
        let holders =
            [| for i in 0 .. cs.Length - 1 do
                   for k in 0 .. signatureSize - 1 do
                       if cs[i].Signature[k] <> emptyBucket then
                           { Bucket = k; Value = cs[i].Signature[k]; Index = i } |]
        Array.Sort (holders, Comparison byBucketValueIndex)
        let place = Array.create (cs.Length * signatureSize) -1
        holders |> Array.iteri (fun p h -> place[h.Index * signatureSize + h.Bucket] <- p)
        fun i ->
            let marked = marks.Value
            let near = ResizeArray ()
            for k in 0 .. signatureSize - 1 do
                let start = place[i * signatureSize + k]
                if start >= 0 then
                    let mutable p = start + 1
                    while p < holders.Length
                          && holders[p].Bucket = k
                          && holders[p].Value = holders[start].Value
                          && inBand i holders[p].Index do
                        let j = holders[p].Index
                        if marked[j] <> i then
                            marked[j] <- i
                            if similar i j then near.Add j
                        p <- p + 1
            near.Sort ()
            near.ToArray ()
    let following = if minShared > 0.0 then byBucket () else sweep
    Array.Parallel.init cs.Length following
    |> Seq.mapi (fun i js -> js |> Seq.map (fun j -> cs[i], cs[j]))
    |> Seq.concat
    |> List.ofSeq

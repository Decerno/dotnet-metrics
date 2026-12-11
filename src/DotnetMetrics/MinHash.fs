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

let signature tokens =
    let signature = Array.create signatureSize emptyBucket
    for g in trigramHashes tokens do
        let m = mix g
        let k = int (m &&& int64 (signatureSize - 1))
        if m < signature[k] then signature[k] <- m
    signature

/// The share of buckets two signatures agree on, of those not empty in both.
let sharedEstimate (a: int64 array) (b: int64 array) =
    let mutable same = 0
    let mutable empty = 0
    for k in 0 .. signatureSize - 1 do
        if a[k] = b[k] then
            if a[k] = emptyBucket then empty <- empty + 1 else same <- same + 1
    if empty = signatureSize then 0.0 else float same / float (signatureSize - empty)

let trigrams tokens = trigramHashes tokens |> Array.distinct |> Array.sort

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

/// The pairs whose sizes are within maxGap of the larger, as a share of it, and
/// that share at least minShared trigrams, by estimate and then exactly. The
/// candidates come sorted by size, so once one is too far from a every later
/// one is too.
let similarPairs (sortKey: Candidate<'T> -> 'K) maxGap minShared (candidates: Candidate<'T> seq) =
    let cs = candidates |> Seq.sortBy (fun c -> c.Size, sortKey c) |> Array.ofSeq
    [ for i in 0 .. cs.Length - 1 do
          let mutable j = i + 1
          while j < cs.Length && float (cs[j].Size - cs[i].Size) <= maxGap * float cs[j].Size do
              if sharedEstimate cs[i].Signature cs[j].Signature >= minShared
                 && shared cs[i].Trigrams cs[j].Trigrams >= minShared then
                  yield cs[i], cs[j]
              j <- j + 1 ]

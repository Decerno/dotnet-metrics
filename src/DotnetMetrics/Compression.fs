/// Compression as a measure of information: an upper bound on Kolmogorov
/// complexity. What is compressed is a token stream with layout, comments and
/// local names gone (see the language adapters), so a size reflects the code's
/// shape rather than its spelling.
///
/// A file's redundancy is the share of its token stream compression removes.
/// Two definitions are near-duplicates when their normalized compression
/// distance (Li, Chen, Li, Ma and Vitanyi, 2004)
///   NCD(x, y) = (C(xy) - min(C(x), C(y))) / max(C(x), C(y))
/// is at most maxDistance. Optionally a token-index pair can also qualify
/// by the fraction of tokens it preserves in order.
///
/// Definitions under minTokens aren't compared. F# says the same in fewer
/// tokens: sumProd, from Roy, Cordy and Koschke's editing scenarios,
/// takes 51 tokens in C#, 42 in VB and 38 in F#, so F# has a lower minimum.
module DotnetMetrics.Compression

let maxDistance = 0.35
let minTokens = 40
let minTokensFSharp = 30
let minimumTokens (limits: Limits) =
    function
    | SourceLanguage.FSharp -> limits.FSharpDuplicateTokens
    | SourceLanguage.CSharp | SourceLanguage.VisualBasic -> limits.DuplicateTokens

let minShared = 0.12

let tokenText (tokens: string list) = String.concat " " tokens

let sizeOf tokens = Deflate.compressedSize (tokenText tokens)

let redundancy tokens =
    let text = tokenText tokens
    let n = Deflate.utf8Size text
    if n > 0 then Some (max 0.0 (1.0 - float (Deflate.compressedSize text) / float n)) else None

let ncd cxy cx cy =
    let hi = max cx cy
    if hi = 0 then 0.0 else float (cxy - min cx cy) / float hi

let distance (a: string) ca (b: string) cb =
    ncd (Deflate.compressedSize (a + " " + b)) ca cb

type Unit =
    { Place: Place
      Language: SourceLanguage
      Tokens: string list }

/// Add same-language token matches to the trigram candidates. Use input
/// indices for identity, since two definitions can start on the same line.
let private withTokenPairs overlap (units: Unit array) (candidates: MinHash.Candidate<int * byte array> array) pairs =
    let additional =
        units
        |> Array.indexed
        |> Array.groupBy (fun (_, u) -> u.Language)
        |> Seq.collect (fun (_, group) ->
            group
            |> Array.map (fun (_, u) -> u.Tokens)
            |> TokenIndex.similarPairs overlap
            |> Seq.map (fun (i, j) -> candidates[fst group[i]], candidates[fst group[j]], true))
    // Take indexed pairs first so a pair from both searches is still
    // eligible for the ordered check when compression rejects it.
    Seq.append additional (pairs |> Seq.map (fun (a, b) -> a, b, false))
    |> Seq.distinctBy (fun (a, b, _) ->
        let i, j = fst a.Item, fst b.Item
        struct (min i j, max i j))
    |> Array.ofSeq

/// minN gives the fewest tokens a definition needs, by language.
/// Zero overlap leaves the existing MinHash search alone.
let verifyPairs overlap ordered (units: Unit seq) maxD (minN: SourceLanguage -> int) : Duplicate list =
    let eligible = units |> Seq.filter (fun u -> List.length u.Tokens >= minN u.Language) |> Array.ofSeq
    let candidates =
        eligible
        |> Array.Parallel.mapi (fun i u ->
            let bytes = Deflate.utf8 (tokenText u.Tokens)
            let signature, trigrams = MinHash.signatureAndTrigrams u.Tokens
            { MinHash.Item = i, bytes
              MinHash.Size = Deflate.bytesCompressedSize bytes
              MinHash.Signature = signature
              MinHash.Trigrams = trigrams })
    let place (c: MinHash.Candidate<int * byte array>) = eligible[fst c.Item].Place
    let key c = (place c).Path, (place c).Line, (place c).Column
    let pairs = MinHash.similarPairs key maxD minShared candidates
    let tokens =
        if ordered > 0.0 then eligible |> Array.map (fun u -> Array.ofList u.Tokens)
        else [||]
    let verify indexed x y =
        let px, py = place x, place y
        if Place.nested px py then None
        else
            let a, b = if key x > key y then y, x else x, y
            let d = ncd (Deflate.joinedCompressedSize (snd a.Item) (snd b.Item)) a.Size b.Size
            let found score = { Distance = d; OrderedOverlap = score; A = place a; B = place b }
            if d <= maxD then Some (found None)
            elif indexed && ordered > 0.0 then
                TokenIndex.orderedOverlap ordered tokens[fst a.Item] tokens[fst b.Item]
                |> Option.map (Some >> found)
            else None
    (if overlap > 0.0 then
         withTokenPairs overlap eligible candidates pairs
         |> Array.Parallel.map (fun (a, b, indexed) -> verify indexed a b)
     else
         Array.ofList pairs |> Array.Parallel.map (fun (a, b) -> verify false a b))
    |> Array.choose id
    |> List.ofArray
    |> List.sortBy (fun (p: Duplicate) -> p.Distance, p.A.Path, p.A.Line, p.B.Path, p.B.Line)

let nearDuplicatesWithOverlap overlap units maxD minN = verifyPairs overlap 0.0 units maxD minN

let nearDuplicates units maxD minN = nearDuplicatesWithOverlap 0.0 units maxD minN

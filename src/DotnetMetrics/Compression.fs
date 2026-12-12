/// Compression as a measure of information: an upper bound on Kolmogorov
/// complexity. What is compressed is a token stream with layout, comments and
/// local names gone (see the language adapters), so a size reflects the code's
/// shape rather than its spelling.
///
/// A file's redundancy is the share of its token stream compression removes.
/// Two definitions are near-duplicates when their normalized compression
/// distance (Li, Chen, Li, Ma and Vitanyi, 2004)
///   NCD(x, y) = (C(xy) - min(C(x), C(y))) / max(C(x), C(y))
/// is at most maxDistance.
///
/// Definitions under minTokens aren't compared. F# says the same in fewer
/// tokens: sumProd, from Roy, Cordy and Koschke's editing scenarios,
/// takes 51 tokens in C#, 42 in VB and 38 in F#, so F# has a lower minimum.
module DotnetMetrics.Compression

let maxDistance = 0.35
let minTokens = 40
let minTokensFSharp = 30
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
      Language: string
      Tokens: string list }

let within (a: Place) (b: Place) =
    a.Path = b.Path && a.Line <= b.Line && b.EndLine <= a.EndLine

/// minN gives the fewest tokens a definition needs, by language.
let nearDuplicates (units: Unit seq) maxD (minN: string -> int) : Duplicate list =
    let candidates =
        units
        |> Seq.filter (fun u -> List.length u.Tokens >= minN u.Language)
        |> Array.ofSeq
        |> Array.Parallel.map (fun u ->
            let bytes = Deflate.utf8 (tokenText u.Tokens)
            let signature, trigrams = MinHash.signatureAndTrigrams u.Tokens
            { MinHash.Item = u.Place, bytes
              MinHash.Size = Deflate.bytesCompressedSize bytes
              MinHash.Signature = signature
              MinHash.Trigrams = trigrams })
    MinHash.similarPairs (fun (c: MinHash.Candidate<Place * byte array>) -> (fst c.Item).Path, (fst c.Item).Line) maxD minShared candidates
    |> Array.ofList
    |> Array.Parallel.map (fun (x, y) ->
        let (px: Place, _), (py: Place, _) = x.Item, y.Item
        if within px py || within py px then None
        else
            let a, b = if compare (px.Path, px.Line) (py.Path, py.Line) > 0 then y, x else x, y
            let d = ncd (Deflate.joinedCompressedSize (snd a.Item) (snd b.Item)) a.Size b.Size
            if d <= maxD then Some { Distance = d; A = fst a.Item; B = fst b.Item } else None)
    |> Array.choose id
    |> List.ofArray
    |> List.sortBy (fun (p: Duplicate) -> p.Distance, p.A.Path, p.A.Line, p.B.Path, p.B.Line)

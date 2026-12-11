/// Copied code, token by token. A body is its normalized tokens (see
/// Syntax.bodyTokens), and every run of `window` of them, locals numbered by
/// first appearance within the run, is a window. A definition's clone density
/// is the share of its windows that also occur in another definition of the
/// same language, one it neither contains nor lies within. A window of
/// structure alone (brackets, else, return $0 ;) is shared by no one and
/// left out of the share. Unlike
/// Compression's near-duplicates, this finds a block copied into a longer
/// definition, and says which lines on both sides. Clones that copy the
/// same code form a family (see familiesOf).
module DotnetMetrics.Clones

open System.Collections.Generic

let window = 20

/// Definitions with fewer windows are too short to judge.
let minWindows = 3

let minDensity = 0.2

/// The most each language's editing scenarios allow while all still found
/// at a window of 20; VB and F# say the same in fewer tokens.
let minSharedWindows = 6
let minSharedWindowsVB = 5
let minSharedWindowsFSharp = 3

/// A language's shared-window threshold and its default.
let private sharedWindows language =
    match language with
    | "vb" -> "min-shared-windows-vb", minSharedWindowsVB
    | "fsharp" -> "min-shared-windows-fsharp", minSharedWindowsFSharp
    | _ -> "min-shared-windows", minSharedWindows

let sharedWindowsKey = sharedWindows >> fst

/// Bits per token below which shared code is table-like (case labels, runs
/// of closers) rather than copied logic.
let minEntropy = 2.5

type Settings =
    { Window: int
      MinDensity: float
      /// By language.
      MinSharedWindows: string -> int
      MinEntropy: float }

let defaults =
    { Window = window
      MinDensity = minDensity
      MinSharedWindows = sharedWindows >> snd
      MinEntropy = minEntropy }

type Unit =
    { Place: Place
      Language: string
      Tokens: BodyToken array }

let private textCode = Fnv.text Fnv.offset

/// Each window's key, a hash of its tokens with locals numbered $0, $1... by
/// first appearance within it, in the order the windows start.
let keys size (tokens: BodyToken array) : int64 array =
    let ids = Dictionary<string, int> ()
    let local =
        tokens
        |> Array.map (fun t ->
            if not t.Local then -1
            else
                match ids.TryGetValue t.Text with
                | true, i -> i
                | _ ->
                    ids[t.Text] <- ids.Count
                    ids.Count - 1)
    let codes = tokens |> Array.map (fun t -> textCode t.Text)
    let numberCodes = Array.init size (fun i -> textCode $"${i}")
    let numbered = Array.zeroCreate ids.Count
    let seenAt = Array.create ids.Count -1
    Array.init (max 0 (tokens.Length - size + 1)) (fun start ->
        let mutable h = Fnv.offset
        let mutable next = 0
        for k in start .. start + size - 1 do
            let l = local[k]
            if l < 0 then h <- Fnv.step h codes[k]
            else
                if seenAt[l] <> start then
                    seenAt[l] <- start
                    numbered[l] <- next
                    next <- next + 1
                h <- Fnv.step h numberCodes[numbered[l]]
        h)

/// Whether each window, in the order they start, holds more than structure
/// (see BodyToken): a name other than a local, an operator, or a call or
/// index of a local. Brackets, else, return $0 ; and the like alone don't.
let carriers size (tokens: BodyToken array) : bool array =
    let carries i =
        not tokens[i].Structure || (tokens[i].Text = "(" || tokens[i].Text = "[") && i > 0 && tokens[i - 1].Local
    let before = Array.zeroCreate (tokens.Length + 1)
    for i in 0 .. tokens.Length - 1 do
        before[i + 1] <- before[i] + (if carries i then 1 else 0)
    Array.init (max 0 (tokens.Length - size + 1)) (fun start -> before[start + size] > before[start])

/// The lines the window starting at start spans.
let windowLines size (tokens: BodyToken array) start =
    { FromLine = tokens[start].Line; ToLine = tokens[start + size - 1].Line }

/// Overlapping and adjacent ranges joined, in line order.
let mergeRanges (ranges: LineRange list) : LineRange list =
    ranges
    |> List.sortBy _.FromLine
    |> List.fold
        (fun merged r ->
            match merged with
            | last :: rest when r.FromLine <= last.ToLine + 1 -> { last with ToLine = max last.ToLine r.ToLine } :: rest
            | _ -> r :: merged)
        []
    |> List.rev

let private nested (a: Place) (b: Place) = Compression.within a b || Compression.within b a

/// Where the first windows of each key start, as many as matches allows.
let private matchedStarts (matches: Map<int64, int>) (windows: (int * int64) array) =
    let left = Dictionary<int64, int> (matches)
    [ for start, key in windows do
          match left.TryGetValue key with
          | true, n when n > 0 ->
              left[key] <- n - 1
              yield start
          | _ -> () ]

let private byPlace (p: Place) = p.Path, p.Line, p.Name

/// The Shannon entropy of tokens, a local standing for itself wherever it occurs.
let tokenEntropy (tokens: BodyToken seq) =
    tokens |> Seq.map (fun t -> if t.Local then "$" + t.Text else t.Text) |> Entropy.entropy

/// The tokens the windows starting at starts cover, each once.
let covered size (tokens: BodyToken array) (starts: int seq) =
    starts |> Seq.collect (fun s -> seq { s .. s + size - 1 }) |> Seq.distinct |> Seq.map (Array.get tokens)

/// The units holding each key that two units or more hold.
let private sharedOwners (keptOf: int64 array array) =
    let all = Array.concat keptOf
    let owner = keptOf |> Array.mapi (fun i ks -> Array.create ks.Length i) |> Array.concat
    System.Array.Sort (all, owner)
    let owners = Dictionary<int64, int list> ()
    let mutable from = 0
    while from < all.Length do
        let mutable until = from + 1
        while until < all.Length && all[until] = all[from] do
            until <- until + 1
        if until - from > 1 && seq { from + 1 .. until - 1 } |> Seq.exists (fun k -> owner[k] <> owner[from]) then
            owners[all[from]] <- owner[from .. until - 1] |> Array.distinct |> List.ofArray
        from <- until
    owners

/// The windows two units share: keys ascending, each with how many times it
/// matched, and their sum.
type private Shared = { Keys: int64 array; Counts: int array; Windows: int }

/// A clone, its unit, and what it shares with each partner, in the partners' order.
type private Scored = { Unit: int; Clone: Clone; Shared: (int * Shared) list }

/// The clones among units that all share one language.
let private scoreAll (s: Settings) minShared (units: Unit array) : Scored list =
    // The same key can carry in one body and not another: ( carries after a local.
    let windowsOf =
        units
        |> Array.map (fun u ->
            let carry = carriers s.Window u.Tokens
            keys s.Window u.Tokens |> Array.indexed |> Array.filter (fun (start, _) -> carry[start]))
    let owners = sharedOwners (windowsOf |> Array.map (Array.map snd))
    let countsOf =
        windowsOf |> Array.map (fun ws -> lazy (ws |> Array.map snd |> Array.filter owners.ContainsKey |> Array.countBy id |> Map.ofArray))
    let score i : Scored option =
        let unit = units[i]
        let own = windowsOf[i]
        let keysWith =
            countsOf[i].Value
            |> Map.toList
            |> List.collect (fun (k, _) ->
                owners[k] |> List.filter (fun j -> j <> i && not (nested unit.Place units[j].Place)) |> List.map (fun j -> j, k))
            |> List.groupBy fst
            |> List.map (fun (j, pairs) -> j, List.map snd pairs)
        let matchesWith j (ks: int64 list) =
            ks |> List.map (fun k -> k, min countsOf[i].Value[k] countsOf[j].Value[k]) |> Map.ofList
        let partners =
            keysWith
            |> List.choose (fun (j, ks) ->
                let matches = matchesWith j ks
                let n = Seq.sum matches.Values
                if n < minShared then None
                else
                    let bits = tokenEntropy (covered s.Window unit.Tokens (matchedStarts matches own))
                    if bits >= s.MinEntropy then Some (j, matches, n, bits) else None)
            |> List.sortBy (fun (j, _, n, _) -> -n, byPlace units[j].Place)
        if partners.IsEmpty then None
        else
            let clonedPerKey =
                partners
                |> List.collect (fun (_, matches, _, _) -> Map.toList matches)
                |> List.groupBy fst
                |> List.map (fun (k, counts) -> k, counts |> List.map snd |> List.max)
            let cloned = clonedPerKey |> List.sumBy snd
            let carried = windowsOf[i].Length
            let linesOf j matches =
                matchedStarts matches windowsOf[j] |> List.map (windowLines s.Window units[j].Tokens) |> mergeRanges
            Some
                { Unit = i
                  Clone =
                    { Place = unit.Place
                      Language = unit.Language
                      Density = float cloned / float carried
                      ClonedWindows = cloned
                      TotalWindows = carried
                      Partners =
                        partners
                        |> List.map (fun (j, matches, n, bits) ->
                            { ClonePartner.Place = units[j].Place
                              SharedWindows = n
                              OwnLines = linesOf i matches
                              PartnerLines = linesOf j matches
                              Entropy = bits }) }
                  Shared =
                    partners
                    |> List.map (fun (j, matches, n, _) ->
                        j, { Keys = Array.ofSeq matches.Keys; Counts = Array.ofSeq matches.Values; Windows = n }) }
    List.init units.Length id
    |> List.filter (fun i -> units[i].Tokens.Length - s.Window + 1 >= minWindows && countsOf[i].Value.Count > 0)
    |> List.choose score

/// How many windows two units' shared windows have in common.
let private common (a: Shared) (b: Shared) =
    let mutable x, y, n = 0, 0, 0
    while x < a.Keys.Length && y < b.Keys.Length do
        if a.Keys[x] < b.Keys[y] then x <- x + 1
        elif b.Keys[y] < a.Keys[x] then y <- y + 1
        else
            n <- n + min a.Counts[x] b.Counts[y]
            x <- x + 1
            y <- y + 1
    n

/// The share of the larger of two partner pairs' shared windows they must
/// have in common to join one family. A pair sharing a whole method has an
/// idiom in common with any pair sharing that idiom in the method; this keeps
/// such a copy out of the idiom's family.
let familyOverlap = 0.25

let private lineCount (ranges: LineRange list) = ranges |> List.sumBy (fun r -> r.ToLine - r.FromLine + 1)

/// The families among clones of one language. Each partner pair starts as its
/// own family; two pairs that meet at a definition join when what they share
/// with it has at least minShared windows in common, the floor a pair needs,
/// and at least familyOverlap of the larger's. A definition that shares one
/// block with some and another block with others so belongs to two families
/// rather than chaining them into one. Pairs meet at every scored definition,
/// listed or not, but only pairs with a listed clone at one end make families.
let private familiesOf minShared (units: Unit array) (listed: Set<int>) (scored: Scored list) : CloneFamily list =
    let ids = Dictionary<struct (int * int), int> ()
    let pairId i j =
        let key = struct (min i j, max i j)
        match ids.TryGetValue key with
        | true, id -> id
        | _ ->
            ids[key] <- ids.Count
            ids.Count - 1
    let rows =
        scored
        |> List.map (fun c ->
            c,
            Seq.zip c.Clone.Partners c.Shared
            |> Seq.filter (fun (_, (j, _)) -> listed.Contains c.Unit || listed.Contains j)
            |> Seq.map (fun (p, (j, shared)) -> p, (pairId c.Unit j, j, shared))
            |> Array.ofSeq)
    let parent = Array.init ids.Count id
    let rec find x =
        if parent[x] = x then x
        else
            let root = find parent[x]
            parent[x] <- root
            root
    for _, pairs in rows do
        for x in 0 .. pairs.Length - 1 do
            for y in x + 1 .. pairs.Length - 1 do
                let (_, (px, _, sx)), (_, (py, _, sy)) = pairs[x], pairs[y]
                let rx, ry = find px, find py
                let floor = max minShared (int (ceil (familyOverlap * float (max sx.Windows sy.Windows))))
                if rx <> ry && common sx sy >= floor then parent[rx] <- ry
    let lines = Dictionary<int, Dictionary<int, LineRange list>> ()
    let add family unit ranges =
        let members =
            match lines.TryGetValue family with
            | true, m -> m
            | _ ->
                let m = Dictionary<int, LineRange list> ()
                lines[family] <- m
                m
        members[unit] <- ranges @ (match members.TryGetValue unit with | true, r -> r | _ -> [])
    for c, pairs in rows do
        for p, (id, j, _) in pairs do
            let family = find id
            add family c.Unit p.OwnLines
            add family j p.PartnerLines
    let pairs = ids.Values |> Seq.countBy find |> dict
    [ for KeyValue (family, members) in lines ->
          let members =
              [ for KeyValue (unit, ranges) in members -> { Definition = units[unit].Place; Lines = mergeRanges ranges } ]
              |> List.sortBy (fun m -> -lineCount m.Lines, byPlace m.Definition)
          { Language = units[0].Language
            CopiedLines = members |> List.sumBy (_.Lines >> lineCount)
            Pairs = pairs[family]
            Members = members } ]

/// Clones at or above MinDensity whose partners share at least
/// MinSharedWindows windows for their language carrying MinEntropy bits, each language on its
/// own, most copied first; and the families they form, most copied lines first.
let analyzeWith (s: Settings) (units: Unit seq) : Clone list * CloneFamily list =
    let found =
        units
        |> Seq.groupBy _.Language
        |> Seq.map (fun (language, group) ->
            let units = Array.ofSeq group
            let minShared = s.MinSharedWindows language
            let scored = scoreAll s minShared units
            let clones = scored |> List.filter (fun c -> c.Clone.Density >= s.MinDensity)
            clones, familiesOf minShared units (clones |> List.map _.Unit |> Set.ofList) scored)
        |> List.ofSeq
    found
    |> List.collect (fst >> List.map _.Clone)
    |> List.sortBy (fun c -> -c.Density, -c.ClonedWindows, byPlace c.Place),
    found
    |> List.collect snd
    |> List.sortBy (fun f -> -f.CopiedLines, -f.Members.Length, byPlace f.Members.Head.Definition)

/// The clones analyzeWith finds.
let detectWith (s: Settings) (units: Unit seq) : Clone list = analyzeWith s units |> fst

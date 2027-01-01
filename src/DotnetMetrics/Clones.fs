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
let private windowsByLanguage =
    function
    | SourceLanguage.VisualBasic -> minSharedWindowsVB, (fun (t: Limits) -> t.MinSharedWindowsVB)
    | SourceLanguage.FSharp -> minSharedWindowsFSharp, (fun (t: Limits) -> t.MinSharedWindowsFSharp)
    | SourceLanguage.CSharp -> minSharedWindows, (fun (t: Limits) -> t.MinSharedWindows)

let sharedWindows limits language = snd (windowsByLanguage language) limits

/// Bits per token below which shared code is table-like (case labels, runs
/// of closers) rather than copied logic.
let minEntropy = 2.5

type Settings =
    { Window: int
      MinDensity: float
      /// By language.
      MinSharedWindows: SourceLanguage -> int
      MinEntropy: float }

let defaults =
    { Window = window
      MinDensity = minDensity
      MinSharedWindows = windowsByLanguage >> fst
      MinEntropy = minEntropy }

type Unit =
    { Place: Place
      Language: SourceLanguage
      Tokens: BodyToken array }

let private textCode = Fnv.text Fnv.offset

/// Each window's key, a hash of its tokens with locals numbered $0, $1... by
/// first appearance within it, in the order the windows start.
let keys size (tokens: BodyToken array) : int64 array =
    let ids = Dictionary<string, int> ()
    let local =
        tokens
        |> Array.map (fun t ->
            if not t.IsWindowLocal then -1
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
        tokens[i].IsContent || (tokens[i].Text = "(" || tokens[i].Text = "[") && i > 0 && tokens[i - 1].IsWindowLocal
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

let byPlace (p: Place) = p.Path, p.Line, p.Column, p.Name

/// The Shannon entropy of tokens, a local standing for itself wherever it occurs.
let tokenEntropy (tokens: BodyToken seq) =
    tokens |> Seq.map (fun t -> if t.IsWindowLocal then "$" + t.Text else t.Text) |> Entropy.entropy

/// The tokens the windows starting at starts cover, each once.
let covered size (tokens: BodyToken array) (starts: int seq) =
    starts |> Seq.collect (fun s -> seq { s .. s + size - 1 }) |> Seq.distinct |> Seq.map (Array.get tokens)

/// The windows two units share: keys ascending, each with how many times it
/// matched, and their sum.
type private Shared = { Keys: int64 array; Counts: int array; Windows: int }

/// A clone, its unit, and what it shares with each partner, in the partners' order.
type private Scored = { Unit: int; Clone: Clone; Shared: (int * Shared) list }

/// Units whose bodies are the same but for their locals' names and their lines,
/// so that what one shares with any other unit, all do.
type private Copies =
    { Members: int array
      /// Where each carrying window starts, and its key.
      Windows: (int * int64) array
      /// How often each key occurs that another unit holds too.
      Counts: Map<int64, int> }

let private bodyKey (tokens: BodyToken array) =
    let locals = Dictionary<string, int> ()
    tokens
    |> Array.map (fun t ->
        let text =
            if not t.IsWindowLocal then t.Text
            else
                match locals.TryGetValue t.Text with
                | true, i -> $"\u0001{i}"
                | _ ->
                    locals[t.Text] <- locals.Count
                    $"\u0001{locals.Count - 1}"
        if not t.IsContent then "\u0002" + text else text)
    |> String.concat "\u0000"

/// The copies among units, and which of them hold each key that two units or more hold.
let private copiesIn size (units: Unit array) =
    let bodies =
        units
        |> Array.indexed
        |> Array.groupBy (fun (_, u) -> bodyKey u.Tokens)
        |> Array.map (fun (_, members) ->
            let tokens = (snd members[0]).Tokens
            // The same key can carry in one body and not another: ( carries after a local.
            let carry = carriers size tokens
            Array.map fst members, keys size tokens |> Array.indexed |> Array.filter (fun (start, _) -> carry[start]))
    let holders = Dictionary<int64, ResizeArray<int>> ()
    bodies |> Array.iteri (fun i (_, windows) ->
        for key in windows |> Seq.map snd |> Seq.distinct do
            match holders.TryGetValue key with
            | true, found -> found.Add i
            | _ -> holders.Add (key, ResizeArray [ i ]))
    let shared key = holders[key].Count > 1 || (fst bodies[holders[key][0]]).Length > 1
    let copies =
        bodies |> Array.map (fun (members, windows) ->
            { Members = members
              Windows = windows
              Counts = windows |> Array.map snd |> Array.filter shared |> Array.countBy id |> Map.ofArray })
    copies, holders

/// What copies share with others: the windows, their bits per token, and
/// where they start in either.
type private Match = { With: int; Shared: Shared; Bits: float; OwnStarts: int list; OtherStarts: int list }

/// A CloneMatch by unit: the copies of a body, those of the other, and their lines.
type private MatchedCopies =
    { Windows: int
      Entropy: float
      Own: (int * LineRange list) array
      Others: (int * LineRange list) array }

/// The clones among units that all share one language, and their matches. What they share is
/// worked out once for all copies of a body, and only lines for each unit.
let private scoreAll (s: Settings) minShared (units: Unit array) : Scored list * MatchedCopies list =
    let copies, holders = copiesIn s.Window units
    let rank = Array.zeroCreate units.Length
    units |> Array.indexed |> Array.sortBy (fun (_, u) -> byPlace u.Place) |> Array.iteri (fun at (i, _) -> rank[i] <- at)
    let linesOf i starts = starts |> List.map (windowLines s.Window units[i].Tokens) |> mergeRanges
    let matchesOf a =
        let own = copies[a]
        own.Counts
        |> Map.toList
        |> List.collect (fun (key, _) -> [ for b in holders[key] do if b <> a || own.Members.Length > 1 then b, key ])
        |> List.groupBy fst
        |> List.choose (fun (b, pairs) ->
            let matches = pairs |> List.map (fun (_, key) -> key, min own.Counts[key] copies[b].Counts[key]) |> Map.ofList
            let windows = Seq.sum matches.Values
            if windows < minShared then None
            else
                let bitsAt copies starts = tokenEntropy (covered s.Window units[copies.Members[0]].Tokens starts)
                let starts = matchedStarts matches own.Windows
                let otherStarts = matchedStarts matches copies[b].Windows
                // either may use more locals for the same windows; the pair is one either way
                let bits = max (bitsAt own starts) (bitsAt copies[b] otherStarts)
                if bits < s.MinEntropy then None
                else
                    Some
                        { With = b
                          Shared = { Keys = Array.ofSeq matches.Keys; Counts = Array.ofSeq matches.Values; Windows = windows }
                          Bits = bits
                          OwnStarts = starts
                          OtherStarts = otherStarts })
    let scoreCopies a =
        let own = copies[a]
        let matches =
            matchesOf a
            |> List.map (fun m -> m, copies[m.With].Members |> Array.map (fun j -> j, linesOf j m.OtherStarts))
        let score i : Scored option =
            let unit = units[i]
            let partners =
                [| for m, others in matches do
                       let others = others |> Array.filter (fun (j, _) -> j <> i && not (nested unit.Place units[j].Place))
                       if others.Length > 0 then
                           let ownLines = linesOf i m.OwnStarts
                           for j, lines in others do
                               m, j, { ClonePartner.Place = units[j].Place
                                       SharedWindows = m.Shared.Windows
                                       OwnLines = ownLines
                                       PartnerLines = lines
                                       Entropy = m.Bits } |]
                |> Array.sortBy (fun (m, j, _) -> (int64 -m.Shared.Windows <<< 32) + int64 rank[j])
            if partners.Length = 0 then None
            else
                let cloned =
                    HashSet<Shared> (partners |> Seq.map (fun (m, _, _) -> m.Shared), HashIdentity.Reference)
                    |> Seq.collect (fun shared -> Seq.zip shared.Keys shared.Counts)
                    |> Seq.groupBy fst
                    |> Seq.sumBy (fun (_, counts) -> counts |> Seq.map snd |> Seq.max)
                Some
                    { Unit = i
                      Clone =
                        { Place = unit.Place
                          Language = unit.Language
                          Density = float cloned / float own.Windows.Length
                          ClonedWindows = cloned
                          TotalWindows = own.Windows.Length
                          Partners = [ for _, _, partner in partners -> partner ] }
                      Shared = [ for m, j, _ in partners -> j, m.Shared ] }
        let matched (m: Match, others) =
            let partners i = others |> Array.exists (fun (j, _) -> j <> i && not (nested units[i].Place units[j].Place))
            let partnered j = own.Members |> Array.exists (fun i -> j <> i && not (nested units[i].Place units[j].Place))
            struct (min a m.With, max a m.With),
            { Windows = m.Shared.Windows
              Entropy = m.Bits
              Own = [| for i in own.Members do if partners i then i, linesOf i m.OwnStarts |]
              Others = if m.With = a then [||] else others |> Array.filter (fst >> partnered) }
        if units[own.Members[0]].Tokens.Length - s.Window + 1 < minWindows || own.Counts.IsEmpty then [], []
        else own.Members |> Array.toList |> List.choose score, matches |> List.map matched |> List.filter (fun (_, m) -> m.Own.Length > 0)
    let scored, matched = List.init copies.Length scoreCopies |> List.unzip
    scored |> List.concat |> List.sortBy _.Unit, matched |> List.concat |> List.distinctBy fst |> List.map snd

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
    let join x y = parent[find x] <- find y
    for _, pairs in rows do
        // pairs that share the very same windows here always join
        let alike = Dictionary<Shared, int> (HashIdentity.Reference)
        for _, (id, _, shared) in pairs do
            match alike.TryGetValue shared with
            | true, first -> join id first
            | _ -> alike.Add (shared, id)
        let distinct = Array.ofSeq alike
        for x in 0 .. distinct.Length - 1 do
          for y in x + 1 .. distinct.Length - 1 do
            let (KeyValue (sx, px)), (KeyValue (sy, py)) = distinct[x], distinct[y]
            let floor = max minShared (int (ceil (familyOverlap * float (max sx.Windows sy.Windows))))
            if find px <> find py && common sx sy >= floor then join px py
    let lines = Dictionary<int, Dictionary<int, LineRange list>> ()
    let add family unit ranges =
        let members =
            match lines.TryGetValue family with
            | true, m -> m
            | _ ->
                let m = Dictionary<int, LineRange list> ()
                lines[family] <- m
                m
        members[unit] <- ranges @ members.GetValueOrDefault (unit, [])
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
/// own, most copied first; what they match, most shared windows first; and the
/// families they form, most copied lines first.
let analyzeAll (s: Settings) (units: Unit seq) : Clone list * CloneMatch list * CloneFamily list =
    let found =
        units
        |> Seq.groupBy _.Language
        |> Seq.map (fun (language, group) ->
            let units = Array.ofSeq group
            let minShared = s.MinSharedWindows language
            let scored, matched = scoreAll s minShared units
            let clones = scored |> List.filter (fun c -> c.Clone.Density >= s.MinDensity)
            let listed = clones |> List.map _.Unit |> Set.ofList
            let members copies =
                [ for i, lines in copies -> { Definition = units[i].Place; Lines = lines } ] |> List.sortBy (_.Definition >> byPlace)
            let matches =
                [ for m in matched do
                      if Seq.append m.Own m.Others |> Seq.exists (fst >> listed.Contains) then
                          { SharedWindows = m.Windows; Entropy = m.Entropy; Definitions = members m.Own; Others = members m.Others } ]
            clones, matches, familiesOf minShared units listed scored)
        |> List.ofSeq
    found
    |> List.collect (fun (clones, _, _) -> clones |> List.map _.Clone)
    |> List.sortBy (fun c -> -c.Density, -c.ClonedWindows, byPlace c.Place),
    found
    |> List.collect (fun (_, matches, _) -> matches)
    |> List.sortBy (fun m -> -m.SharedWindows, byPlace m.Definitions.Head.Definition, m.Others |> List.tryHead |> Option.map (_.Definition >> byPlace)),
    found
    |> List.collect (fun (_, _, families) -> families)
    |> List.sortBy (fun f -> -f.CopiedLines, -f.Members.Length, byPlace f.Members.Head.Definition)

/// The clones and families analyzeAll finds.
let analyzeWith (s: Settings) (units: Unit seq) : Clone list * CloneFamily list =
    let clones, _, families = analyzeAll s units
    clones, families

/// The clones analyzeWith finds.
let detectWith (s: Settings) (units: Unit seq) : Clone list = analyzeWith s units |> fst

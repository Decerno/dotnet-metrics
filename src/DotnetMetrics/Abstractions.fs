/// Abstraction opportunities: code shapes that recur across definitions with
/// different arguments, often enough that one method could replace them.
/// Ported from jolt-metrics' metrics.abstraction, itself after babble (Cao,
/// Kunkel, Nandi, Willsey, Tatlock and Polikarpova, POPL 2023) and Stitch
/// (Bowers, Olausson, Wong, Grand, Tenenbaum, Ellis and Solar-Lezama, POPL
/// 2023), without the e-graph: no rewrites are needed once the front end has
/// seen through parentheses and this., so every body goes into one
/// hash-consed tree and equal subtrees are one class.
///
/// Pairs of classes are anti-unified (Plotkin, A Note on Inductive
/// Generalisation, 1970): the most specific pattern both fit, the same pair of
/// differing subtrees always the same variable. A variable may stand only
/// where a parameter could; a local is never kept concrete, and a local the
/// pattern declares stays a local of the new method. Pairs are only made
/// inside a bucket of classes that agree wherever no variable may stand, the
/// only ones that can anti-unify, sorted by a sketch of their shape, each
/// with its next few neighbours (Hernández and Stolfo's sorted neighbourhood,
/// SIGMOD 1995). Patterns are matched back over the classes, scored as Stitch
/// does, and taken greedily, each spending the code it covers.
///
/// What a pattern saves is measured in bits, after Allamanis and Sutton's
/// idiom mining (FSE 2014) and Allamanis, Barr, Bird, Devanbu, Marron and
/// Sutton's loop idioms (TSE 2018): a node counts by how unlikely the code's
/// own grammar finds it where it stands, so syntax the grammar dictates, and
/// shapes any C# code is full of, are worth little.
///
/// Full references: docs/references.md, entries 39 to 44.
module DotnetMetrics.Abstractions

open System
open System.Collections.Generic
open DotnetMetrics.TermGraph
open DotnetMetrics.AntiUnification
open DotnetMetrics.PatternUses

/// The fewest syntax nodes a pattern can have.
let minSize = 8

/// The most parameters a pattern can take.
let maxArity = 4

/// How many opportunities the result keeps.
let maxResults = 50

/// The fewest uses that make a pattern worth a method.
let minUses = 2

/// The most statements a shared run skips in a row on either side.
let maxGap = 2

/// The fewest statements a shared run that skips any matches.
let minMatched = 3

/// The least share of its span on each side a run that skips statements matches.
let minMatchDensity = 0.6

/// What a search looks for: the project's abstractions and shared-runs thresholds.
type Search = { MinSize: int; MaxArity: int; MinUses: int; MaxResults: int; Gaps: StatementRuns.Gaps }

/// The nodes a method's definition costs beyond its body and a node per
/// parameter, as Stitch counts them.
let definitionNodes = 3

/// The command-line flag that skips the search.
[<Literal>]
let SkipFlag = "--no-abstractions"

/// What a pattern shows when every file it is used in changed after it was read.
let sourceChanged = "(its source changed after it was read)"

/// What extracting a pattern of so many bits and parameters, used uses times,
/// saves in bits: each use is then the choice of the new method among the
/// nodes of its kind, its arguments staying; the definition costs the pattern
/// and, as in Stitch, a node per parameter and definitionNodes more, at perNode bits a node.
let saving (bits: float) (nodesOfKind: int64) (perNode: float) arity uses =
    let choice = Math.Log2 (float nodesOfKind / float uses)
    float uses * (bits - choice) - (bits + float (arity + definitionNodes) * perNode)

/// What a search found, each list most saving first and chosen on its own, so
/// the same code can be in both.
type Found =
    { /// Shapes that recur across definitions.
      Recurring: Abstraction list
      /// Runs of statements copy candidates share.
      Runs: Abstraction list }

/// What so many uses of a pattern save, in bits.
let private valueOf (g: Graph) (grammar: Grammar.Grammar) (shapes: Shaped array) : int -> Shaped -> float =
    let measured = Dictionary<Pattern, struct (float * int voption)> (HashIdentity.Structural)
    for s in shapes do
        measured[s.Pattern] <- struct (Grammar.bitsOf g grammar s.Pattern, Grammar.rootKind g grammar s.Pattern)
    fun uses s ->
        match measured[s.Pattern] with
        | struct (bits, ValueSome root) -> saving bits grammar.Nodes[root] grammar.PerNode s.Arity uses
        | _ -> 0.0

/// The patterns whose uses save something, each with its matches, largest first.
let private worthwhile (g: Graph) value minUses ids (shapes: Shaped array) =
    let index = indexOf g ids
    shapes
    |> Array.Parallel.choose (fun s ->
        let found = matched g index s
        let uses = found |> Array.sumBy (fun c -> g.Roots[c])
        if uses >= minUses && value uses s > 0.0 then
            let found = found |> Array.sortBy (fun c -> -g.Size[c], c)
            Some { Shaped = s; Matched = found; Consumed = found |> Array.map (consumed g s.Pattern) }
        else None)

/// The pattern as class c, one of its matches, reads where it first occurs.
let private shownAt (g: Graph) (units: (Place * Term) array) (read: string -> string) syntaxOf (p: Pattern) c =
    let struct (u, node) = g.First[c]
    let place, term = units[u]
    let roots =
        match p with
        | PNode (_, kids) when isRun g c -> Array.map2 (fun kid at -> struct (kid, at)) kids g.Statements[c]
        | _ -> [| struct (p, node) |]
    PatternText.render (syntaxOf place.Path) term (read place.Path) roots

/// The abstractions worth extracting from definitions: seeds says which lines
/// copy candidates share. read gives a path's source, to show each pattern as
/// written.
let opportunities (search: Search) (seeds: StatementRuns.Seed list) (units: (Place * Term) array) (read: string -> string) (syntaxOf: string -> PatternSyntax) : Found =
    let seeds = StatementRuns.located units seeds
    let own, nodeClasses = graphOf search.MinSize (Array.map snd units) (StatementRuns.unitsIn seeds)
    let labelHash = labelHashes ()
    let rigid = rigidKeys own labelHash
    let g, runPairs, gapsPerUse = StatementRuns.add own rigid nodeClasses search.MinSize search.Gaps units read seeds
    let ids =
        [| for c in 0 .. own.Own - 1 do
               if own.Size[c] >= search.MinSize && flagged ClassFlags.Root own.Flags[c] then c |]
    let pairs = Array.append (candidatePairs g labelHash rigid ids search.MinUses) runPairs
    let shapes = patternsOf g search.MinSize search.MaxArity pairs
    let grammar = Grammar.grammarOf g
    let value = valueOf g grammar shapes
    // a statement a use steps over moves out of the way: a node's bits each
    let gapsOf c = gapsPerUse.GetValueOrDefault (c, 0.0)
    let cost c = gapsOf c * grammar.PerNode
    let runs, recurring =
        shapes
        |> worthwhile g value search.MinUses (Array.append ids [| g.Own .. g.Label.Length - 1 |])
        |> Array.partition (fun s -> isRun g s.Matched[0])
    let best pool =
        choose g value cost pool search.MinUses search.MaxResults
        |> List.map (fun (s, live, taken, uses, save, sites) ->
            { Pattern =
                // a file can change on disk after it was measured: then another use shows the pattern
                let shown = live |> Seq.choose (fun c -> try Some (shownAt g units read syntaxOf s.Shaped.Pattern c) with _ -> None) |> Seq.cache
                shown
                |> Seq.tryFind _.AsWritten
                |> Option.orElse (Seq.tryHead shown)
                |> Option.map _.Text
                |> Option.defaultValue sourceChanged
              Size = s.Shaped.Size
              Arity = s.Shaped.Arity
              Uses = uses
              Saving = int (Math.Round save)
              Sites = sites |> List.map (fun u -> fst units[u])
              Gaps = taken |> Array.sumBy (fun (c, n) -> float n * gapsOf c) |> Math.Round |> int })
    { Recurring = best recurring; Runs = best runs }

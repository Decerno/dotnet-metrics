module DotnetMetrics.Tests.InformationTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private commit delta = { Sha = "s"; Date = "d"; Subject = ""; Delta = delta; Files = [] }

[<Tests>]
let tests =
    testList "information" [
        testList "entropy" [
            test "words split at case changes" {
                Check.equal (Entropy.words "createUser HTTPServer x_y2z") [ "create"; "user"; "http"; "server"; "x"; "y"; "z" ] ""
            }
            test "two equally likely words are one bit" { Check.equal (Entropy.entropy [ "a"; "b" ]) 1.0 "" }
            test "nothing is zero" { Check.equal (Entropy.entropy []) 0.0 "" }
            test "too little history gets no score" {
                Check.allEqual (Entropy.zScores [ 1.0; 2.0; 3.0 ]) None ""
            }
            test "a spike stands out" {
                let commits = [ for i in 1 .. 20 -> commit (if i % 2 = 0 then 0.1 else -0.1) ] @ [ commit 50.0 ]
                let unusual = Entropy.unusualChanges commits 3.0
                Check.equal (unusual |> List.map _.Commit.Delta) [ 50.0 ] ""
            }
            test "surprisal needs words" {
                Check.equal (Entropy.surprisals [ Map [ "a", 3 ]; Map [ "b", 3 ] ]) [ None; None ] ""
            }
            test "test files are scored against test files when copies in them are looked for" {
                let check = String.replicate 12 "Assert.Equal(order.Total, invoice.Total); "
                let odd = String.concat " " [ for w in [ "quantum"; "flux"; "capacitor"; "nebula"; "orbit"; "plasma" ] -> String.replicate 10 (w + "Value(); ") ]
                let files =
                    [ for i in 1 .. 15 -> $"tests/T{i}.cs", $"class T {{ void Check() {{ {check} }} }}"
                      yield "tests/Odd.cs", $"class T {{ void Check() {{ {odd} }} }}" ]
                let run inTests = Core.analyzeFiles files { Core.defaultOptions with IncludeTests = inTests }
                let off = run false
                Check.isTrue (off.Files |> List.forall (fun f -> f.Context.Surprisal.IsNone)) "tests aside"
                Check.isEmpty off.UnusualFiles ""
                let on = run true
                Check.isTrue (on.Files |> List.forall (fun f -> f.Context.Surprisal.IsSome)) "each test file scored"
                Check.equal (on.UnusualFiles |> List.map (fun f -> f.Path, f.Test)) [ "tests/Odd.cs", true ] ""
                Check.stringContains (Report.render on 10) "| tests/Odd.cs (test) |" "marked"
            }
        ]
        testList "compression" [
            test "identical code is distance zero or near it" {
                let tokens = [ for i in 1 .. 60 -> $"t{i % 7}" ]
                let s = Compression.sizeOf tokens
                Check.isLessThan (Compression.distance (Compression.tokenText tokens) s (Compression.tokenText tokens) s) 0.2 ""
            }
            test "repetition is redundant" {
                Check.isGreaterThan (Compression.redundancy (List.replicate 100 "same")).Value 0.8 ""
                Check.isNone (Compression.redundancy []) ""
            }
            test "ncd" {
                Check.equal (Compression.ncd 10 10 10) 0.0 ""
                Check.equal (Compression.ncd 0 0 0) 0.0 ""
            }
            test "the token index recovers reordered pairs and still applies compression" {
                // Reverse two-token chunks so every trigram changes, while the
                // same long identifiers still compress well together.
                let names = [ for i in 1 .. 20 -> $"UpdateProductDetailsForStore{i}WithLatestInformationFromSupplier{101 - i}" ]
                let reordered = names |> List.chunkBySize 2 |> List.rev |> List.concat
                let definition path tokens : Compression.Unit =
                    { Place = { Path = path; Name = "Update"; Span = fixtureSpan { FromLine = 1; ToLine = 10 } 2 }
                      Language = SourceLanguage.CSharp
                      Tokens = tokens @ tokens }
                let a, b = definition "a.cs" names, definition "b.cs" reordered
                let run overlap distance units =
                    Compression.nearDuplicatesWithOverlap overlap units distance (fun _ -> 40)
                Check.isEmpty (run 0.0 Compression.maxDistance [ a; b ]) "off"
                let found = run 1.0 Compression.maxDistance [ b; a ]
                Check.equal (found |> List.map (fun d -> d.A.Path, d.B.Path)) [ "a.cs", "b.cs" ] "full token overlap"
                Check.isEmpty (run 1.0 0.0 [ a; b ]) "distance still matters"
                Check.isEmpty (run 1.0 Compression.maxDistance [ a; { b with Language = SourceLanguage.VisualBasic } ]) "supplemental search stays in-language"
                Check.isEmpty (run 1.0 Compression.maxDistance [ a; { b with Place = a.Place } ]) "contained"
                Check.isEmpty (run 1.0 Compression.maxDistance [ a; { b with Tokens = b.Tokens.Tail } ]) "minimum token count"
            }
            test "ordered verification preserves compression distance and explains additional matches" {
                let body call = String.replicate 6 $"Save(product); {call}(product); "
                let a, b = body "Notify", body "Publish"
                let files =
                    [ "a.cs", $"class A {{ void SaveAll(Product product) {{ {a} }} }}"
                      "b.cs", $"class B {{ void SaveAll(Product product) {{ {b} }} }}" ]
                let options minimum =
                    let limits = Map [ "max-distance", 0.0; "min-token-overlap", 0.7; "min-ordered-overlap", minimum ]
                    { Core.defaultOptions with Thresholds = Map [ "duplicates", limits ] }
                Check.isEmpty (Core.analyzeFiles files (options 0.0)).Duplicates "compression alone"
                let r = Core.analyzeFiles files (options 0.8)
                Check.equal r.Duplicates.Length 1 "same pair from both sources"
                let d = r.Duplicates.Head
                Check.isTrue (d.Distance > 0.0 && d.OrderedOverlap.Value >= 0.8) "separate scores"
                Check.stringContains (Json.render r) "ordered_overlap" "JSON"
                Check.stringContains (Report.render r 10) (Report.orderedScore d) "Markdown"
                Check.stringContains (Html.render r 10) (Report.orderedScore d) "HTML"
                Check.isEmpty (Core.analyzeFiles files (options 1.0)).Duplicates "strict"
                Check.isNonEmpty (Thresholds.problems (limit "duplicates" "min-ordered-overlap" 0.8)) "requires token candidates"
            }
            test "overlapping candidate sources leave one result per pair" {
                let body = String.replicate 8 "SaveProduct(product); UpdateStock(product); "
                let files = [ for i in 1 .. 3 -> $"S{i}.cs", $"class S{i} {{ void Save(Product product) {{ {body} }} }}" ]
                let baseline = Core.analyzeFiles files Core.defaultOptions
                let opts = { Core.defaultOptions with Thresholds = limit "duplicates" "min-token-overlap" 0.8 }
                let indexed = Core.analyzeFiles files opts
                Check.equal baseline.Duplicates.Length 3 "all three pairs"
                Check.equal indexed.Duplicates baseline.Duplicates "no double counting"
                Check.stringContains (Report.duplicatesIntro indexed.Thresholds false) "80%" "active threshold"
                for invalid in [ -0.01; 1.01 ] do
                    Check.equal (Thresholds.problems (limit "duplicates" "min-token-overlap" invalid))
                        [ "duplicates.min-token-overlap should be between 0 and 1" ] ""
            }
            test "near-duplicates pair copies, not containment" {
                let body = [ for i in 1 .. 80 -> $"tok{i % 13}" ]
                let unit path line endLine tokens = { Compression.Place = { Path = path; Name = $"f{line}"; Span = fixtureSpan { FromLine = line; ToLine = endLine } 2 }; Compression.Language = SourceLanguage.CSharp; Compression.Tokens = tokens }
                let found = Compression.nearDuplicates [ unit "a.cs" 1 9 body; unit "b.cs" 1 9 (body @ [ "x" ]); unit "a.cs" 2 4 body ] 0.35 (fun _ -> 40)
                Check.isNonEmpty found ""
                Check.isFalse (found |> List.exists (fun d -> d.A.Path = "a.cs" && d.B.Path = "a.cs")) "one inside the other is no pair"
            }
        ]
        test "FNV-1a gives the published 64-bit values" {
            Check.equal (Fnv.text Fnv.offset "") 0xcbf29ce484222325L "empty"
            Check.equal (Fnv.text Fnv.offset "a") 0xaf63dc4c8601ec8cL "a"
            Check.equal (Fnv.text Fnv.offset "foobar") 0x85944171f73967e8L "foobar"
        }
        testList "prefix hashes" [
            let prime = System.Numerics.BigInteger.Pow (2I, 61) - 1I
            let radix = System.Numerics.BigInteger 0x9E3779B97F4A7C1UL % prime
            let polynomial (values: uint64 seq) =
                values |> Seq.fold (fun h v -> (h * radix + System.Numerics.BigInteger v) % prime) 0I |> uint64
            let values = Array.init 200 (fun k -> uint64 (Fnv.step Fnv.offset (int64 (k % 7))))
            let hash = PrefixHash.stretches values
            test "a stretch hashes as its polynomial modulo 2^61 - 1" {
                for start, length in [ 0, 0; 0, 1; 3, 17; 0, 200; 150, 50 ] do
                    Check.equal (hash start length) (polynomial values[start .. start + length - 1]) $"{start}+{length}"
            }
            test "equal stretches hash alike, in one sequence and across two" {
                let other = PrefixHash.stretches (Array.append [| 1UL; 2UL |] values)
                Check.equal (hash 0 70) (hash 7 70) "a period of 7 apart"
                Check.equal (hash 5 40) (other 7 40) "two sequences"
            }
            test "unequal stretches hash apart" {
                let hashes = [ for start in 0 .. 6 -> hash start 50 ]
                Check.equal (List.distinct hashes).Length 7 "every offset within the period"
                Check.isFalse (hash 0 2 = hash 0 3) "lengths"
            }
        ]
        testList "minhash" [
            test "equal sets agree in every bucket" {
                let tokens = [ for i in 1 .. 50 -> string i ]
                Check.equal (MinHash.sharedEstimate (MinHash.signature tokens) (MinHash.signature tokens)) 1.0 ""
                Check.equal (MinHash.shared (MinHash.trigrams tokens) (MinHash.trigrams tokens)) 1.0 ""
            }
            test "signatures are stable across runs" {
                Check.equal (MinHash.signature [ "a"; "b"; "c" ]) (MinHash.signature [ "a"; "b"; "c" ]) ""
            }
            let candidate item size tokens =
                let signature, trigrams = MinHash.signatureAndTrigrams tokens
                { MinHash.Item = item; MinHash.Size = size; MinHash.Signature = signature; MinHash.Trigrams = trigrams }
            // every pair of a size-sorted sweep, as similarPairs gave them before it looked pairs up by bucket
            let sweep maxGap minShared (cs: MinHash.Candidate<int> list) =
                let cs = cs |> List.sortBy (fun c -> c.Size, c.Item) |> Array.ofList
                [ for i in 0 .. cs.Length - 1 do
                      for j in i + 1 .. cs.Length - 1 do
                          if float (cs[j].Size - cs[i].Size) <= maxGap * float cs[j].Size
                             && MinHash.sharedEstimate cs[i].Signature cs[j].Signature >= minShared
                             && MinHash.shared cs[i].Trigrams cs[j].Trigrams >= minShared then
                              yield cs[i].Item, cs[j].Item ]
            let found maxGap minShared cs =
                MinHash.similarPairs (fun (c: MinHash.Candidate<int>) -> c.Item) maxGap minShared cs |> List.map (fun (a, b) -> a.Item, b.Item)
            testProperty "pairs are those of a size-sorted sweep, in its order" <| fun (units: (byte * byte array * byte list) list) ->
                // signatures mostly empty and two values per bucket, so pairs often share a single bucket; few sizes, so the band's edge is often met
                let cs =
                    units
                    |> List.mapi (fun i (size, buckets, trigrams) ->
                        { MinHash.Item = i
                          MinHash.Size = 1 + int size % 40
                          MinHash.Signature = Array.init 32 (fun k -> if k < buckets.Length && buckets[k] % 16uy < 2uy then int64 (buckets[k] % 16uy) else System.Int64.MaxValue)
                          MinHash.Trigrams = trigrams |> List.map (fun t -> int64 (t % 6uy)) |> List.distinct |> List.sort |> Array.ofList })
                [ 0.0; 0.12; 0.5 ]
                |> List.forall (fun minShared ->
                    [ 0.0; 0.35; 1.0 ] |> List.forall (fun maxGap -> found maxGap minShared cs = sweep maxGap minShared cs))
            test "candidates agreeing in every bucket pair once" {
                let tokens = [ for i in 1 .. 50 -> string i ]
                let cs = [ for i in 0 .. 9 -> candidate i 100 tokens ]
                let pairs = found 0.35 0.12 cs
                Check.equal pairs.Length 45 ""
                Check.equal pairs (sweep 0.35 0.12 cs) ""
            }
        ]
        testList "baseline" [
            let entry name score =
                { Kind = QueueKind.Definition DefinitionKind.Method; Name = name; Path = "a.cs"; Lines = { FromLine = 1; ToLine = 2 }; Metrics = [ QueueMetric.Checked FunctionRule.Cyclomatic, score ]; Changes = None
                  Violations = []; Severity = Warning; Actions = []; Score = score }
            test "fixed, improved, worse, new, unchanged" {
                let before = [ entry "gone" 1.0; entry "better" 5.0; entry "worse" 2.0; entry "same" 3.0 ]
                let after = [ entry "better" 4.0; entry "worse" 6.0; entry "same" 3.0; entry "fresh" 1.0 ]
                let s = Baseline.compareQueues before after None
                Check.equal (s.Fixed |> List.map _.Name) [ "gone" ] ""
                Check.equal (s.Improved |> List.map _.Entry.Name) [ "better" ] ""
                Check.equal (s.Worse |> List.map _.Entry.Name) [ "worse" ] ""
                Check.equal (s.New |> List.map _.Name) [ "fresh" ] ""
                Check.equal s.Unchanged 1 ""
                Check.equal s.Improved.Head.Changed [ { Metric = QueueMetric.Checked FunctionRule.Cyclomatic; Before = 5.0; After = 4.0 } ] ""
            }
            let at line score = { entry "M" score with Lines = { FromLine = line; ToLine = 2 } }
            test "overloads pair by line, not by rank" {
                let before = [ at 10 10.0; at 20 5.0 ]
                let s = Baseline.compareQueues before [ at 20 6.0; at 10 3.0 ] None
                Check.equal (s.Improved |> List.map (fun c -> c.Entry.Line, c.BeforeScore)) [ 10, 10.0 ] ""
                Check.equal (s.Worse |> List.map (fun c -> c.Entry.Line, c.BeforeScore)) [ 20, 5.0 ] ""
                let s = Baseline.compareQueues before [ at 20 5.0 ] None
                Check.equal (s.Fixed |> List.map _.Line) [ 10 ] ""
                Check.equal s.Unchanged 1 ""
                Check.isEmpty s.Improved ""
            }
            test "baseline metrics distinguish thresholds, call counts and unfamiliar keys" {
                let json =
                    """{"findings":[{"kind":"method","name":"M","path":"a.cs","line":1,"end_line":2,
                         "severity":"warning","score":1,"metrics":{"cyclomatic":4,"fan_in":2,"future_metric":7,"reach":null}}]}"""
                let metrics = Json.readQueue json |> Result.map (List.collect _.Metrics)
                Check.equal metrics (Ok [ QueueMetric.Checked FunctionRule.Cyclomatic, 4.0
                                          QueueMetric.FanIn, 2.0
                                          QueueMetric.UnknownBaselineMetric "future-metric", 7.0 ]) ""
            }
            test "metrics compare as the JSON baseline rounds them" {
                let withMi mi score = { entry "m" score with Metrics = [ QueueMetric.Checked FunctionRule.Maintainability, mi ] }
                let s = Baseline.compareQueues [ withMi 37.123 5.0 ] [ withMi 37.12345 4.0 ] None
                Check.isEmpty s.Improved.Head.Changed ""
            }
            test "an entry from a file not read is not fixed" {
                let s = Baseline.compareQueues [ entry "gone" 1.0 ] [] (Some Set.empty)
                Check.isEmpty s.Fixed ""
                Check.equal s.NotAnalyzed.Length 1 ""
            }
        ]
    ]

module DotnetMetrics.Tests.TokenIndexTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private sweep minOverlap (tokens: string list array) =
    let counts = tokens |> Array.map (List.countBy id >> Map.ofList)
    [| for i in 0 .. tokens.Length - 1 do
           for j in i + 1 .. tokens.Length - 1 do
               if not tokens[i].IsEmpty && not tokens[j].IsEmpty then
                   let common =
                       counts[i]
                       |> Map.toList
                       |> List.sumBy (fun (t, n) -> min n (Map.tryFind t counts[j] |> Option.defaultValue 0))
                   let larger = max tokens[i].Length tokens[j].Length
                   if float common / float larger >= minOverlap then yield i, j |]

[<Tests>]
let tests =
    testList "token index" [
        test "ordered overlap agrees with exhaustive subsequences including repeated tokens" {
            let rec subsequences = function
                | [] -> Set.singleton []
                | h :: t ->
                    let rest = subsequences t
                    Set.union rest (Set.map (fun xs -> h :: xs) rest)
            let inputs =
                [ for n in 1 .. 5 do
                      for mask in 0 .. (1 <<< n) - 1 do
                          let tokens = [ for i in 1 .. n -> string ((mask >>> (i - 1)) &&& 1) ]
                          yield Array.ofList tokens, subsequences tokens ]
            for a, xs in inputs do
                for b, ys in inputs do
                    let longest = Set.intersect xs ys |> Seq.map List.length |> Seq.max
                    let score = float longest / float (max a.Length b.Length)
                    for limit in [ 0.25; 0.5; 0.8; 1.0 ] do
                        let expected = if score >= limit then Some score else None
                        Check.equal (TokenIndex.orderedOverlap limit a b) expected "banded LCS"
            Check.isNone (TokenIndex.orderedOverlap 0.8 [||] [||]) "empty bodies"
        }
        test "all streams up to four tokens agree with a full multiset sweep" {
            let rec streams length =
                [ if length = 0 then yield []
                  else
                      for tail in streams (length - 1) do
                          for t in [ "a"; "b"; "c" ] do yield t :: tail ]
            let tokens = [| for n in 4 .. -1 .. 0 do yield! streams n |]
            for cutoff in [ 0.0; 0.01; 0.25; 1.0 / 3.0; 0.5; 2.0 / 3.0; 0.75; 1.0 ] do
                let actual = TokenIndex.similarPairs cutoff tokens
                Check.equal (Array.sort actual) (sweep cutoff tokens) $"cutoff {cutoff}"
                Check.equal (TokenIndex.similarPairs cutoff tokens) actual "repeatable order"
        }
        test "an exact share qualifies even when multiplying rounds up" {
            let tokens = [| List.replicate 100 "a"; List.replicate 14 "a" |]
            Check.equal (TokenIndex.similarPairs 0.14 tokens) [| 0, 1 |] "at cutoff"
            Check.isEmpty (TokenIndex.similarPairs (System.Math.BitIncrement 0.14) tokens) "above cutoff"
        }
        test "a common prefix shared by every definition keeps every pair" {
            let tokens = Array.create 300 (List.replicate 40 "set")
            let pairs = TokenIndex.similarPairs 0.8 tokens
            Check.equal pairs.Length (300 * 299 / 2) ""
        }
    ]

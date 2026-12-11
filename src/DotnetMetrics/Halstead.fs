/// Halstead complexity metrics from operator and operand occurrences.
module DotnetMetrics.Halstead

let private log2 (x: float) = log x / log 2.0

let calculate (operators: string list) (operands: string list) : HalsteadMeasures =
    let n1 = operators |> List.distinct |> List.length
    let n2 = operands |> List.distinct |> List.length
    let bigN1 = List.length operators
    let bigN2 = List.length operands
    let n = n1 + n2
    let bigN = bigN1 + bigN2
    let estimated =
        if n1 > 0 && n2 > 0 then float n1 * log2 (float n1) + float n2 * log2 (float n2)
        else 0.0
    let volume = if n > 0 then float bigN * log2 (float n) else 0.0
    let difficulty = if n2 > 0 then float n1 / 2.0 * (float bigN2 / float n2) else 0.0
    let effort = difficulty * volume
    { N1Distinct = n1
      N2Distinct = n2
      N1 = bigN1
      N2 = bigN2
      Vocabulary = n
      Length = bigN
      EstimatedLength = estimated
      Volume = volume
      Difficulty = difficulty
      Effort = effort
      Time = effort / 18.0
      Bugs = if volume > 0.0 then volume / 3000.0 else 0.0 }

let empty = calculate [] []

/// The mean of the scopes that hold any code: an empty function has nothing to
/// measure and must not drag the average down.
let average (hs: HalsteadMeasures list) : HalsteadMeasures =
    match hs |> List.filter (fun h -> h.Length > 0) with
    | [] -> empty
    | measured ->
        let n = float (List.length measured)
        let meanI f = int (round (List.sumBy (f >> float) measured / n))
        let meanF f = List.sumBy f measured / n
        { N1Distinct = meanI _.N1Distinct
          N2Distinct = meanI _.N2Distinct
          N1 = meanI _.N1
          N2 = meanI _.N2
          Vocabulary = meanI _.Vocabulary
          Length = meanI _.Length
          EstimatedLength = meanF _.EstimatedLength
          Volume = meanF _.Volume
          Difficulty = meanF _.Difficulty
          Effort = meanF _.Effort
          Time = meanF _.Time
          Bugs = meanF _.Bugs }

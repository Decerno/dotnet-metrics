/// Cyclomatic complexity: 1 plus a function's decision points. The language
/// adapters map syntax to a flat list of decision kinds; this applies the count.
module DotnetMetrics.Cyclomatic

let complexity (decisions: string list) = 1 + List.length decisions

/// A container's complexity: the branches it opens itself plus the complexity
/// of every function it declares.
let fileComplexity (topDecisions: string list) (functionComplexities: int list) =
    List.length topDecisions + List.sum functionComplexities

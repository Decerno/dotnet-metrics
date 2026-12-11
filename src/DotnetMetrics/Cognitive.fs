/// Cognitive complexity over the Flow tree.
///
/// If and Nest add 1 plus their nesting depth; an else-if (an Else wrapping an
/// If) adds a flat 1; Flat (a logical operator run) adds a flat 1; Deep (a
/// closure) adds nothing but nests what it holds.
module DotnetMetrics.Cognitive

let rec complexityAt node depth =
    LargeStack.guard ()
    let inner = depth + 1
    match node with
    | Leaf -> 0
    | Seq (head, tail) -> complexityAt head depth + complexityAt tail depth
    | If (test, thenB, elseB) ->
        1 + depth + complexityAt test inner + complexityAt thenB inner + complexityAt elseB depth
    | Else (If (test, thenB, elseB)) ->
        1 + complexityAt test inner + complexityAt thenB inner + complexityAt elseB depth
    | Else body -> complexityAt body inner
    | Nest body -> 1 + depth + complexityAt body inner
    | Flat body -> 1 + complexityAt body depth
    | Deep body -> complexityAt body inner

let complexity node = complexityAt node 0

let rec nestingAt node depth =
    LargeStack.guard ()
    let inner = depth + 1
    match node with
    | Leaf -> 0
    | Seq (head, tail) -> max (nestingAt head depth) (nestingAt tail depth)
    | If (test, thenB, elseB) ->
        List.max [ inner; nestingAt test inner; nestingAt thenB inner; nestingAt elseB depth ]
    | Else (If _ as elseIf) -> nestingAt elseIf depth
    | Else body -> nestingAt body inner
    | Nest body -> max inner (nestingAt body inner)
    | Flat body -> nestingAt body depth
    | Deep body -> nestingAt body inner

/// How deeply control structures nest; a closure counts as a level for what it holds.
let maxNesting node = nestingAt node 0

/// Flows in sequence, as one tree.
let sequence (flows: Flow seq) =
    Seq.foldBack (fun f acc -> match f, acc with Leaf, _ -> acc | _, Leaf -> f | _ -> Seq (f, acc)) flows Leaf

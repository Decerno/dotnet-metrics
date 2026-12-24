/// What the C# and VB adapters share in reading Roslyn's syntax tree, which
/// both languages' nodes derive from: where a node is, and what lies under it.
module DotnetMetrics.Roslyn

open Microsoft.CodeAnalysis

let private lineSpan (n: SyntaxNode) = n.SyntaxTree.GetLineSpan n.Span
let startLine (n: SyntaxNode) = (lineSpan n).StartLinePosition.Line + 1
let endLine (n: SyntaxNode) = (lineSpan n).EndLinePosition.Line + 1
let startColumn (n: SyntaxNode) = (lineSpan n).StartLinePosition.Character + 1
/// Just past the node's last character.
let endColumn (n: SyntaxNode) = (lineSpan n).EndLinePosition.Character + 1

/// The nodes under n, not descending into (nor yielding) those stop picks.
let within (stop: SyntaxNode -> bool) (n: SyntaxNode) : SyntaxNode seq =
    n.DescendantNodes (fun d -> d = n || not (stop d)) |> Seq.filter (stop >> not)

/// The lines a span of tree covers.
let spanLines (tree: SyntaxTree) (span: Text.TextSpan) =
    let s = tree.GetLineSpan span
    [ s.StartLinePosition.Line + 1 .. s.EndLinePosition.Line + 1 ]

/// A lint finding where n starts.
let findingAt path ruleId (n: SyntaxNode) = Lint.finding path (startLine n) (startColumn n) ruleId

/// Where the names under n that says name something other than a value start.
let labels<'t when 't :> SyntaxNode> (says: 't -> bool) (n: SyntaxNode) =
    n.DescendantNodes ()
    |> Seq.choose (function
        | :? 't as name when says name ->
            let p = name.GetLocation().GetLineSpan().StartLinePosition
            Some (p.Line + 1, p.Character + 1)
        | _ -> None)
    |> Set.ofSeq

/// Read each containing type once per file. A nested type has its own fields.
let fieldsByType<'t when 't :> SyntaxNode> (collect: 't -> Syntax.FieldScope) =
    let cache = System.Collections.Generic.Dictionary<SyntaxNode, Syntax.FieldScope> ()
    fun (node: SyntaxNode) ->
        node.Ancestors ()
        |> Seq.tryPick (function
            | :? 't as t ->
                match cache.TryGetValue t with
                | true, fields -> Some fields
                | _ ->
                    let fields = collect t
                    cache[t] <- fields
                    Some fields
            | _ -> None)
        |> Option.defaultValue Syntax.FieldScope.empty

/// The names name gives n and the nodes around it, outermost first.
let pathOf (name: SyntaxNode -> string option) (n: SyntaxNode) =
    n.AncestorsAndSelf () |> Seq.choose name |> Seq.rev |> String.concat "."

/// The declarations of t's type under t's parent: the parts of a partial type.
let parts<'t when 't :> SyntaxNode> (key: 't -> string) (t: 't) =
    t.Parent.ChildNodes () |> Seq.choose (function :? 't as part when key part = key t -> Some part | _ -> None)

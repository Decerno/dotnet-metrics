/// What the C# and VB adapters share in reading a test from Roslyn's syntax
/// tree: each says how its syntax names namespaces, types, attributes and calls.
module DotnetMetrics.RoslynTests

open Microsoft.CodeAnalysis
open DotnetMetrics.Syntax

type Reader =
    { Language: SourceLanguage
      /// The name of a namespace declaration.
      Namespace: SyntaxNode -> string option
      /// The name of a type declaration as runners write it, generic arity included.
      Type: SyntaxNode -> string option
      /// The attributes on a declaration: each one's name and arguments.
      Attributes: SyntaxNode -> AttributeUse list
      /// An invocation's invoked expression and the last name in it.
      Invoked: SyntaxNode -> (SyntaxNode * string) option
      /// An invocation's arguments.
      Arguments: SyntaxNode -> Argument list
      /// A local function declaration's name.
      Local: SyntaxNode -> string option
      /// Does a token name something, escaped or not?
      Identifier: SyntaxToken -> bool
      /// Does a test's body hold no statements?
      Empty: SyntaxNode -> bool
      /// Does a parent carry on its child's call chain, as x.Should().Be(1) does x.Should()?
      Extends: SyntaxNode -> SyntaxNode -> bool }

/// A name as it reads unescaped: @class or [Class] is Class.
let decoded (n: SyntaxNode) = n.DescendantTokens () |> Seq.map _.ValueText |> String.concat ""

/// The nodes under n that run: a local function's only when the code that
/// runs names it.
let private running (r: Reader) (n: SyntaxNode) =
    let own (x: SyntaxNode) =
        let into (d: SyntaxNode) = obj.ReferenceEquals (d, x) || (r.Local d).IsNone
        List.ofSeq (x.DescendantNodes into), x.DescendantTokens into |> Seq.filter r.Identifier |> Seq.map _.ValueText
    let rec reach (bodies: SyntaxNode list) =
        let parts = bodies |> List.map own
        let named = parts |> Seq.collect snd |> Set.ofSeq
        let nodes = parts |> List.collect fst
        match nodes |> List.filter (fun d -> r.Local d |> Option.exists named.Contains) |> List.except bodies with
        | [] -> nodes
        | more -> reach (bodies @ more)
    reach [ n ]

let private invocations (r: Reader) (n: SyntaxNode) =
    let rec chain (x: SyntaxNode) = if not (isNull x.Parent) && r.Extends x.Parent x then chain x.Parent else x
    [ for node in running r n do
          match r.Invoked node with
          | None -> ()
          | Some (invoked, name) ->
              let top = chain node
              yield
                  { Callee = collapse (invoked.ToString ())
                    Name = name
                    Arguments = r.Arguments node
                    Chain = collapse (top.ToString ())
                    Span = Roslyn.sourceSpan top } ]

/// Read a test declaration. `attributes` contains only the names that mark
/// n as a test. Use `marks` to recognize those attributes when reading settings.
let private facts (r: Reader) (marks: Set<string>) (n: SyntaxNode) (attributes: string list) name kind : TestFacts =
    let outward = n.Ancestors () |> Seq.rev |> List.ofSeq
    let own = r.Attributes n
    let outer = outward |> List.collect r.Attributes
    { Id = runnerName (outward |> List.choose r.Namespace) (outward |> List.choose r.Type) name
      Attributes = attributes
      Traits = own @ outer |> List.map (fun (a, args) -> a, args |> List.map _.Text) |> traits r.Language
      Kind = kind
      Invocations = invocations r n
      Status = testStatus r.Language marks own outer
      TimeoutMs = timeoutOf r.Language marks own
      Empty = r.Empty n
      Naming = DeclaredId
      Source = n.ToString () }

/// Only methods bearing a test attribute are runnable. Read the runner name
/// only for these declarations, since it can differ from the displayed name.
let classify (reader: Reader) marks node attributes kind parameters runnerName =
    let tests =
        if kind = DefinitionKind.Method then List.filter (isTestAttribute marks reader.Language) attributes
        else []
    match tests with
    | [] -> kind, None
    | _ ->
        let test = facts reader marks node tests (runnerName ()) (TestKind.FromParameters parameters)
        DefinitionKind.Test, Some test

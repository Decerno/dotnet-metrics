/// Patterns as code.
module internal DotnetMetrics.PatternText

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open DotnetMetrics.AntiUnification

let private letters = int 'z' - int 'a' + 1

let private varName i = if i < letters then "?" + string (char (int 'a' + i)) else $"?v{i}"

/// Literals, kept as written, then comments and preprocessor lines: raw and
/// triple-quoted strings, verbatim strings, strings and characters.
let private commentary =
    Regex (
        @"(?<lit>(?<q>""{3,})[\s\S]*?\k<q>|(?:@\$*|\$+@)""(?:[^""]|"""")*""|""(?:\\.|[^""\\\n])*""|'(?:\\(?:u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8}|x[0-9A-Fa-f]{1,4}|[0-9]{3}|[^\n])|[^'\\\n])')"
        + @"|//[^\n]*|/\*.*?\*/|^[ \t]*#[^\n]*",
        RegexOptions.Compiled ||| RegexOptions.Singleline ||| RegexOptions.Multiline
    )

/// The same in VB: its comments, a line continued by _, its strings and dates.
let private commentaryVB =
    Regex (
        @"(?<lit>[""“”](?:[^""“”]|[""“”]{2})*[""“”]|\#[ ]*[0-9][^#\n]*\#)"
        + @"|['‘’][^\n]*|(?<=^|[ \t:])REM(?![\w(])[^\n]*|^[ \t]*\#[^\n]*|[ \t]_[ \t]*(?=\r?\n)",
        RegexOptions.Compiled ||| RegexOptions.Multiline ||| RegexOptions.IgnoreCase
    )

/// Spaces a dropped comment can leave: before a closer, or more than one.
let private loose = Regex (@"(?<before>[ \t]+(?=[,)\];]))|(?<run>[ \t]{2,})", RegexOptions.Compiled)

/// Marks a literal's place while the code around it is joined: a character
/// no source text holds.
let private literalMark = '\u0001'

/// Mark where a VB or F# statement starts, the first of its block or a later
/// one: on one line, a separator parts it from the one before.
let private firstMark, private laterMark = '\u0002', '\u0003'

let private statementPlace = Regex ($"[ \t]*[:;]?[ \t]*{laterMark}|{firstMark}", RegexOptions.Compiled)

let private literalPlace = Regex ($"{literalMark}([0-9]+){literalMark}", RegexOptions.Compiled)

/// Code on one line, its comments and preprocessor lines dropped: a line break
/// and its indentation go where code continues across it, as before .Append,
/// ?. or after (, else become one space. Literals keep their text, a line
/// break inside one written \n.
let private oneLine syntax (text: string) =
    let commentary, separator =
        match syntax with
        | VisualBasic -> commentaryVB, " : "
        | FSharp -> commentary, "; "
        | Braces -> commentary, " "
    let literals = List<string> ()
    let bare =
        commentary.Replace (text, fun m ->
            if m.Groups["lit"].Success then
                literals.Add (Regex.Replace (m.Value, @"\r?\n", @"\n"))
                $"{literalMark}{literals.Count - 1}{literalMark}"
            else "")
    let marked = Regex.Replace (bare, @"[ \t]*\r?\n\s*", "\n")
    let joined = Regex.Replace(marked, @"(?<=[(\[])\n|(?<![,{])\n(?=[.,)\]]|\?\.)", "").Replace('\n', ' ').Trim ()
    let tight = loose.Replace (joined, fun m -> if m.Groups["before"].Success then "" else " ")
    let parted = statementPlace.Replace (tight, fun m -> if m.Value.EndsWith laterMark then separator else "")
    literalPlace.Replace (parted, fun m -> literals[int m.Groups[1].Value])

/// Where each statement under the roots starts, and its mark.
let private statementMarks (term: Term) (ends: int array) (roots: int array) =
    [ for r in Seq.skip 1 roots do struct (term.Starts[r], laterMark)
      for r in roots do
          for i in r .. ends[r] - 1 do
              if term.Flags[i] &&& TermFlags.Sequence <> TermFlags.None then
                  let mutable child = i + 1
                  for k in 1 .. term.Children[i] do
                      struct (term.Starts[child], (if k = 1 then firstMark else laterMark))
                      child <- ends[child] ]

/// The statements between two roots of a run that it steps over: from where
/// the first root ends to where the next starts.
let private skipped (term: Term) (ends: int array) (roots: int array) =
    [ for before, after in Array.pairwise roots do
          let between = seq { ends[before] .. after - 1 }
          // chained statements have the rest of their sequence between them
          let steps =
              match term.Statements with
              | Listed -> not (Seq.isEmpty between)
              | Chained -> between |> Seq.exists (fun i -> term.Flags[i] &&& TermFlags.Sequence = TermFlags.None)
          if steps then
              let stop = term.Starts[before] + term.Lengths[before]
              struct (stop, term.Starts[after] - stop) ]

/// A pattern as the code of one of its uses: as written unless a variable
/// stands where its use reads code spelled otherwise, as x is null's null.
type Shown = { Text: string; AsWritten: bool }

/// The pattern as the code of one of its uses, in a file of syntax, reads, its
/// variables ?a, ?b and so on: each root pattern at its node, a run's elements
/// one after another without those between them, and at each copy of a node's code a rewrite dropped.
let render syntax (term: Term) (source: string) (roots: struct (Pattern * int) array) =
    let ends = Terms.ends term
    let holes = List<struct (int * int * int)> ()
    // a copy outside the roots is of code the pattern doesn't show, as the
    // x + 1 of x = x + 1 is to a pattern of x alone
    let shown (e: Echo) =
        roots |> Array.exists (fun (struct (_, at)) -> e.CopyStart >= term.Starts[at] && e.CopyStart + e.CopyLength <= term.Starts[at] + term.Lengths[at])
    let copies = term.Echoes |> Array.filter shown |> Array.groupBy (fun e -> struct (e.Start, e.Length)) |> dict
    let mutable asWritten = true
    let rec walk p i =
        match p with
        | PWhole _ -> ()
        | PVar v ->
            holes.Add (struct (term.Starts[i], term.Lengths[i], v))
            match copies.TryGetValue (struct (term.Starts[i], term.Lengths[i])) with
            | true, es -> for e in es do holes.Add (struct (e.CopyStart, e.CopyLength, v))
            | _ -> ()
            asWritten <- asWritten && term.Flags[i] &&& TermFlags.Respelled = TermFlags.None
        | PNode (_, kids) ->
            let mutable child = i + 1
            for k in kids do
                walk k child
                child <- ends[child]
    for struct (p, at) in roots do walk p at
    let struct (_, first) = roots[0]
    let struct (_, last) = roots[roots.Length - 1]
    // a node's range can leave out parts of it, as F#'s static optimizations
    // (when 'T : float = ...) do: the text spans its holes too
    let start = holes |> Seq.fold (fun m (struct (s, _, _)) -> min m s) term.Starts[first]
    let stop = holes |> Seq.fold (fun m (struct (s, l, _)) -> max m (s + l)) (term.Starts[last] + term.Lengths[last])
    let marks =
        match syntax with
        | Braces -> []
        | VisualBasic
        | FSharp -> statementMarks term ends (roots |> Array.map (fun (struct (_, at)) -> at))
    let gaps = skipped term ends (roots |> Array.map (fun (struct (_, at)) -> at))
    let inserts =
        Seq.concat
            [ marks |> Seq.map (fun (struct (s, mark)) -> struct (s, 0, ValueNone, string mark))
              gaps |> Seq.map (fun (struct (s, l)) -> struct (s, l, ValueNone, "\n"))
              holes |> Seq.map (fun (struct (s, l, v)) -> struct (s, l, ValueSome v, "")) ]
        |> Seq.sortBy (fun (struct (s, l, _, _)) -> struct (s, l))
    let text = Text.StringBuilder ()
    let mutable from = start
    // variables are lettered as they first appear in the text, which a pipe
    // seen through can order differently from the tree
    let names = Dictionary<int, string> ()
    for struct (s, l, variable, mark) in inserts do
        if s >= from then
            let shown =
                match variable with
                | ValueNone -> mark
                | ValueSome v ->
                    if not (names.ContainsKey v) then names[v] <- varName names.Count
                    names[v]
            text.Append(source, from, s - from).Append shown |> ignore
            from <- s + l
    text.Append (source, from, stop - from) |> ignore
    { Text = oneLine syntax (string text); AsWritten = asWritten }

/// LOC: a line is code if it holds code, comment if all it holds is comments,
/// blank otherwise.
module DotnetMetrics.Loc

let zero: Locs = { Loc = 0; Sloc = 0; Cloc = 0; Blank = 0 }

let tally (classes: LineClass seq) =
    classes
    |> Seq.fold
        (fun (acc: Locs) c ->
            let acc = { acc with Loc = acc.Loc + 1 }
            match c with
            | Blank -> { acc with Blank = acc.Blank + 1 }
            | Comment -> { acc with Cloc = acc.Cloc + 1 }
            | Code -> { acc with Sloc = acc.Sloc + 1 })
        zero

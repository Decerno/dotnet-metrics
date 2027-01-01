/// LOC: a line is code if it holds code, comment if all it holds is comments,
/// blank otherwise.
module DotnetMetrics.Loc

let tally (classes: LineClass seq) : Locs =
    let count c = classes |> Seq.filter ((=) c) |> Seq.length
    { Loc = Seq.length classes; Sloc = count Code; Cloc = count Comment; Blank = count Blank }

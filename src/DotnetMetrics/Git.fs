/// What git history says: churn, how often each file changed recently, and how
/// much each commit changed the code's entropy.
module DotnetMetrics.Git

open System
open System.Diagnostics
open System.IO
open System.Text
open System.Text.RegularExpressions

let private run (args: string list) (input: string option) =
    try
        let info = ProcessStartInfo ("git", RedirectStandardOutput = true, RedirectStandardError = true, RedirectStandardInput = input.IsSome, UseShellExecute = false)
        for a in args do info.ArgumentList.Add a
        use p = Process.Start info
        let err = p.StandardError.ReadToEndAsync ()
        // git cat-file --batch answers as it reads, so stdin is fed while stdout drains.
        let write =
            match input with
            | Some text -> Threading.Tasks.Task.Run (fun () -> p.StandardInput.Write text; p.StandardInput.Close ())
            | None -> Threading.Tasks.Task.CompletedTask
        use out = new MemoryStream ()
        p.StandardOutput.BaseStream.CopyTo out
        p.WaitForExit ()
        err.Wait ()
        write.Wait ()
        if p.ExitCode = 0 then Some (out.ToArray ()) else None
    with _ -> None

let private text (bytes: byte array) = Encoding.UTF8.GetString bytes

/// Counts the paths in git log -z --name-only output.
let parseLog dir (log: string) =
    log.Split '\000'
    |> Seq.filter (String.IsNullOrEmpty >> not)
    |> Seq.countBy (Paths.prefixed dir)
    |> Map.ofSeq

/// git finds nothing for a --since before the epoch, so a window this long just
/// means all of history.
let private maxSinceDays = 15000

/// How many commits touched each file under dir in the last days days.
let changes dir days =
    let since = if days <= maxSinceDays then [ $"--since={days}.days" ] else []
    run ([ "-c"; "core.quotePath=false"; "-C"; dir; "log" ] @ since @ [ "--no-merges"; "--name-only"; "-z"; "--format="; "--relative" ]) None
    |> Option.map (text >> parseLog dir)

/// What git ignores under dir, relative to it; directories end with a slash.
let ignored dir =
    run [ "-c"; "core.quotePath=false"; "-C"; dir; "ls-files"; "-z"; "--others"; "--ignored"; "--exclude-standard"; "--directory" ] None
    |> Option.map (fun out -> (text out).Split '\000' |> Array.filter (String.IsNullOrWhiteSpace >> not) |> List.ofArray)

// --- entropy history ----------------------------------------------------

type RawChange = { Path: string; Old: string option; New: string option }
type RawCommit = { Sha: string; Date: string; Subject: string; Changes: RawChange list }

let private rawLine = Regex (@"^:\d+ \d+ ([0-9a-f]+) ([0-9a-f]+) \S+\t(.+)$")

let private blobId (oid: string) = if oid |> Seq.forall ((=) '0') then None else Some oid

let parseRawLog dir (log: string) =
    log.Split '\000'
    |> Seq.filter (String.IsNullOrWhiteSpace >> not)
    |> Seq.map (fun chunk ->
        let lines = chunk.Split '\n' |> Array.map _.TrimEnd('\r')
        let header = lines[0].Split ('\t', 3)
        { Sha = header[0]
          Date = (if header.Length > 1 then header[1] else "")
          Subject = (if header.Length > 2 then header[2] else "")
          Changes =
            lines[1..]
            |> Seq.choose (fun l ->
                let m = rawLine.Match l
                if m.Success then Some { Path = Paths.prefixed dir m.Groups[3].Value; Old = blobId m.Groups[1].Value; New = blobId m.Groups[2].Value }
                else None)
            |> List.ofSeq })
    |> List.ofSeq

/// The blobs git cat-file --batch printed, by id.
let parseBatch (bytes: byte array) =
    let rec go at acc =
        let eol = Array.IndexOf (bytes, byte '\n', at)
        if eol < 0 then acc
        else
            let header = (Encoding.ASCII.GetString (bytes, at, eol - at)).Split ' '
            if header.Length = 3 && header[1] <> "missing" then
                let size = int header[2]
                go (eol + 1 + size + 1) (Map.add header[0] (Encoding.UTF8.GetString (bytes, eol + 1, size)) acc)
            else go (eol + 1) acc
    go 0 Map.empty

let private blobEntropies dir oids =
    oids
    |> List.chunkBySize 200
    |> List.fold
        (fun acc batch ->
            match run [ "-C"; dir; "cat-file"; "--batch" ] (Some (String.concat "\n" batch + "\n")) with
            | Some out -> parseBatch out |> Map.fold (fun m oid source -> Map.add oid (Entropy.sourceEntropy source) m) acc
            | None -> failwith "git cat-file failed")
        Map.empty

let private commitDeltas (commits: RawCommit list) (entropies: Map<string, float>) : Commit list =
    let entropyOf = Option.bind (fun oid -> Map.tryFind oid entropies) >> Option.defaultValue 0.0
    commits
    |> List.choose (fun c ->
        match c.Changes with
        | [] -> None
        | kept ->
            Some
                { Sha = c.Sha
                  Date = c.Date
                  Subject = c.Subject
                  Delta = kept |> List.sumBy (fun ch -> entropyOf ch.New - entropyOf ch.Old)
                  Files = kept |> List.map _.Path })

/// The entropy change of each of the last n first-parent commits, oldest first,
/// over the files keep accepts. A merge counts as one change against its first parent.
let history dir (n: int) keep =
    try
        run [ "-c"; "core.quotePath=false"; "-C"; dir; "log"; "--first-parent"; "--diff-merges=first-parent"
              "--raw"; "--no-abbrev"; "--no-renames"; "--relative"; $"--max-count={n}"; "--reverse"
              "--format=%x00%H%x09%cs%x09%s" ] None
        |> Option.map (fun out ->
            let commits =
                parseRawLog dir (text out)
                |> List.map (fun c -> { c with Changes = c.Changes |> List.filter (fun ch -> keep ch.Path) })
            let oids =
                commits
                |> List.collect (fun c -> c.Changes |> List.collect (fun ch -> Option.toList ch.Old @ Option.toList ch.New))
                |> List.distinct
            commitDeltas commits (blobEntropies dir oids))
    with _ -> None

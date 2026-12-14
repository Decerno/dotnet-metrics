// Runs each fsharp block of the given reference files with `dotnet fsi` and
// compares its last printed lines with the block's `// expect:` comments.
// A file whose text contains "Every block assumes" has its first block put
// before each later block that doesn't start with its own #r lines.
//
//   dotnet fsi scripts/check_examples.fsx references/*.md

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions

let blocks (text: string) =
    [ for m in Regex.Matches (text, @"```fsharp\n(.*?)```", RegexOptions.Singleline) -> m.Groups[1].Value ]

let expected (block: string) =
    [ for line in block.Split '\n' do
          match line.IndexOf "// expect:" with
          | -1 -> ()
          | i -> line.Substring(i + "// expect:".Length).Trim () ]

/// What the script printed, blank lines dropped, and its exit code.
let run (script: string) =
    let info = ProcessStartInfo ("dotnet", $"fsi --quiet \"{script}\"", RedirectStandardOutput = true, RedirectStandardError = true)
    use p = Process.Start info
    let err = p.StandardError.ReadToEndAsync ()
    let out = p.StandardOutput.ReadToEnd ()
    p.WaitForExit ()
    let printed = out.Split '\n' |> Array.map (fun l -> l.Trim ()) |> Array.filter (String.IsNullOrEmpty >> not) |> List.ofArray
    printed, err.Result, p.ExitCode

let work = Directory.CreateTempSubdirectory "check-examples"

/// Each file's blocks, read with \n line endings so a CRLF checkout matches too.
let files =
    [ for path in fsi.CommandLineArgs |> Array.skip 1 do
          let text = File.ReadAllText(path).ReplaceLineEndings "\n"
          path, text, blocks text ]

let failures =
    [ for path, text, all in files do
          let header, body = if text.Contains "Every block assumes" && not all.IsEmpty then all.Head, all.Tail else "", all
          for i, block in List.indexed body do
              let script = Path.Combine (work.FullName, $"block{i + 1}.fsx")
              File.WriteAllText (script, (if block.TrimStart().StartsWith "#r" then block else header + block))
              let printed, err, code = run script
              let expect = expected block
              let ok = code = 0 && (expect.IsEmpty || List.skip (max 0 (printed.Length - expect.Length)) printed = expect)
              printfn "%s %s block %d" (if ok then "ok  " else "FAIL") (Path.GetFileName path) (i + 1)
              if not ok then
                  printfn "  expected: %A" expect
                  printfn "  printed:  %A" (List.skip (max 0 (printed.Length - max 1 expect.Length)) printed)
                  for line in err.Split '\n' |> Array.filter (fun l -> l.Contains "error") |> Array.truncate 3 do
                      printfn "  %s" line
                  yield path, i + 1 ]

work.Delete true

let checkedAny = files |> List.exists (fun (_, _, all) -> not all.IsEmpty)
if not checkedAny then printfn "FAIL no fsharp blocks in the given files"
exit (if failures.IsEmpty && checkedAny then 0 else 1)

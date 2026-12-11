/// Room for deep syntax trees. The parsers nest a list literal, a sequential
/// block or a pipeline one level per item, and the walkers recurse through
/// them; a generated table of 40,000 items overflows the default stack, and
/// .NET can't catch a stack overflow. So a file is analyzed on a thread with
/// a large stack, as the F# compiler does, and the walkers check the room
/// left, so a tree too deep even for that fails one file, not the run.
module DotnetMetrics.LargeStack

open System
open System.Runtime.CompilerServices
open System.Runtime.ExceptionServices
open System.Threading

let size = 256 * 1024 * 1024

/// Raises InsufficientExecutionStackException, which can be caught, when the
/// stack is nearly used up.
let guard () = RuntimeHelpers.EnsureSufficientExecutionStack ()

/// f () on a thread with a stack of bytes, raising what it raises.
let runWith (bytes: int) (f: unit -> 'a) : 'a =
    let result = ref Unchecked.defaultof<'a>
    let error = ref null
    let thread = Thread ((fun () -> try result.Value <- f () with e -> error.Value <- ExceptionDispatchInfo.Capture e), bytes)
    thread.Start ()
    thread.Join ()
    match error.Value with
    | null -> result.Value
    | e when (e.SourceException :? InsufficientExecutionStackException) ->
        failwith $"nested too deeply to analyze: an expression deeper than a {bytes / 1024 / 1024} MB stack can walk"
    | e ->
        e.Throw ()
        Unchecked.defaultof<'a>

/// f () on a thread with a stack of size bytes.
let run f = runWith size f

/// With DOTNET_METRICS_TIMINGS set, each stage's seconds go to stderr as
/// "timing STAGE SECONDS", for benchmarks/run.sh.
module DotnetMetrics.Timing

let private timingsOn = not (System.String.IsNullOrEmpty (System.Environment.GetEnvironmentVariable "DOTNET_METRICS_TIMINGS"))

let timed stage f =
    if not timingsOn then f ()
    else
        let clock = System.Diagnostics.Stopwatch.StartNew ()
        let result = f ()
        eprintfn "timing %s %.2f" stage clock.Elapsed.TotalSeconds
        result

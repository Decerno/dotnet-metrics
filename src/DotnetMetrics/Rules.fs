/// The band a metric value falls in, given its warning and critical limits.
module DotnetMetrics.Rules

/// Higher is worse: over critical is Critical, over warning is Warning.
let band warning critical v =
    if v > critical then Critical
    elif v > warning then Warning
    else Fine

/// Lower is worse, as for the maintainability index: under critical is
/// Critical, at or under warning is Warning.
let lowBand warning critical v =
    if v < critical then Critical
    elif v <= warning then Warning
    else Fine

/// Reaching a limit is enough, as for hotspot risk.
let fromBand warning critical v =
    if v >= critical then Critical
    elif v >= warning then Warning
    else Fine

let flagged b = b <> Fine

let bandName =
    function
    | Fine -> "ok"
    | Warning -> "warning"
    | Critical -> "critical"

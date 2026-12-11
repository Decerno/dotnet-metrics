/// Hotspots: code that is both complex and changing. Risk is 1 minus the
/// distance to the corner where both are highest, on a scale of the project's
/// maxima or the floors, clamped to 0..1.
module DotnetMetrics.Hotspot

let private clamp x = max 0.0 (min 1.0 x)

let private gap top v =
    if top > 0 then clamp (float (top - v) / float top) else 0.0

let risk maxChanges maxComplexity changes complexity =
    let h = gap maxChanges changes
    let v = gap maxComplexity complexity
    clamp (1.0 - sqrt (h * h + v * v))

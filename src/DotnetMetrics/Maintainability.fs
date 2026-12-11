/// The Maintainability Index.
///
/// MIwoc = 171 - 5.2 ln V - 0.23 G - 16.2 ln LOC, scaled to 0..100 and clamped
/// at 0; MIcw = 50 sin (sqrt (2.46 cloc/loc)) is the comment term, as
/// Coleman et al. (1994) give it; the index is their sum. Undefined when the Halstead volume or the size is zero.
module DotnetMetrics.Maintainability

let withoutComments (volume: float) (g: float) (lines: float) =
    max ((171.0 - 5.2 * log volume - 0.23 * g - 16.2 * log lines) * (100.0 / 171.0)) 0.0

let commentWeight loc cloc =
    if loc > 0 then 50.0 * sin (sqrt (2.46 * float cloc / float loc)) else 0.0

let index volume g lines cw : MaintainabilityIndex option =
    if volume > 0.0 && lines > 0.0 then
        let woc = withoutComments volume g lines
        Some { Index = woc + cw; WithoutComments = woc; CommentWeight = cw }
    else None

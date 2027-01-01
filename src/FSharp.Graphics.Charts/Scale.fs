namespace FSharp.Graphics.Charts

open System
open FSharp.Math

/// A linear scale of FSharp.Math, under the name the charts' callers know.
module Linear =
    let create (d0: float) (d1: float) (r0: float32) (r1: float32) : Scale = Scale.create Warp.Linear d0 d1 r0 r1
    let map (s: Scale) (d: float) : float32 = Scale.map s d
    let invert (s: Scale) (px: float32) : float = Scale.invert s px
    let perPixel (s: Scale) : float = Scale.perPixel s

/// Which part of the data a chart shows, and how a wheel and a drag change it: all pure, so a test can drive them.
module Domain =
    /// The domain (d0, d1) zoomed by `k` (below 1 zooms in) about the value `anchor`, which stays where it is; the result stays inside `limits` and is not narrower than `minSpan`.
    let zoom (limits: float * float) (minSpan: float) (k: float) (anchor: float) (d0: float, d1: float) : float * float =
        let (lo, hi) = limits
        let full = hi - lo
        let span = max (min full minSpan) (min full ((d1 - d0) * k))
        let t = if d1 = d0 then 0.5 else (anchor - d0) / (d1 - d0)
        let a = anchor - t * span
        let a = max lo (min (hi - span) a)
        (a, a + span)

    /// The domain moved by `dd`, kept inside `limits` at the same span.
    let pan (limits: float * float) (dd: float) (d0: float, d1: float) : float * float =
        let (lo, hi) = limits
        let span = d1 - d0
        let a = max lo (min (hi - span) (d0 + dd))
        (a, a + span)

namespace FSharp.Math

open System

/// How a domain is bent before it is spread evenly over a length: what makes a scale linear, logarithmic, and so on.  Time is linear; only its ticks and their texts differ.
[<RequireQualifiedAccess>]
type Warp =
    | Linear
    /// Base 10.  Only values above zero have a place.
    | Log
    /// Logarithmic on both sides of zero, linear within about `c` of it: for values of both signs that span decades.
    | Symlog of c: float
    /// sign(v)·|v|^k: 0.5 makes the area of a mark follow its value.
    | Power of k: float

module Warp =
    /// Where a value lies once bent; NaN when it has no place on this warp.
    let apply (w: Warp) (v: float) : float =
        match w with
        | Warp.Linear -> v
        | Warp.Log -> if v > 0.0 then Math.Log10 v else Double.NaN
        | Warp.Symlog c -> float (sign v) * Math.Log10(1.0 + abs v / c)
        | Warp.Power k -> float (sign v) * Math.Pow(abs v, k)

    /// The value that `apply` bends to `t`.
    let back (w: Warp) (t: float) : float =
        match w with
        | Warp.Linear -> t
        | Warp.Log -> Math.Pow(10.0, t)
        | Warp.Symlog c -> float (sign t) * (Math.Pow(10.0, abs t) - 1.0) * c
        | Warp.Power k -> float (sign t) * Math.Pow(abs t, 1.0 / k)

    /// Where `v` lies between `d0` (0) and `d1` (1), outside that too.  A domain of no extent puts everything in the middle, never NaN.
    let fraction (w: Warp) (d0: float) (d1: float) (v: float) : float =
        let a = apply w d0
        let span = apply w d1 - a
        if span = 0.0 then 0.5 else (apply w v - a) / span

/// An invertible map between a domain (data units; a double, because sample numbers and timestamps do not fit a float32) and a length in pixels, which may run backwards.
/// It knows nothing of drawing: an axis labels it, a layout places boxes by it, a pick or a drag goes back through it.
[<Struct>]
type Scale = { Warp: Warp; D0: float; D1: float; R0: float32; R1: float32 }

module Scale =
    let create (warp: Warp) (d0: float) (d1: float) (r0: float32) (r1: float32) : Scale = { Warp = warp; D0 = d0; D1 = d1; R0 = r0; R1 = r1 }

    /// The pixel of a value.
    let map (s: Scale) (v: float) : float32 =
        let t = Warp.fraction s.Warp s.D0 s.D1 v
        s.R0 + float32 t * (s.R1 - s.R0)

    /// The value under a pixel; on a length of no extent, the start of the domain.
    let invert (s: Scale) (px: float32) : float =
        if s.R1 = s.R0 then s.D0
        else
            let a = Warp.apply s.Warp s.D0
            Warp.back s.Warp (a + float ((px - s.R0) / (s.R1 - s.R0)) * (Warp.apply s.Warp s.D1 - a))

    /// The stretch of pixels between two values, in either order: where a box (a bar, a time slot, a node placed by its value) starts and how long it is.
    let span (s: Scale) (a: float) (b: float) : struct (float32 * float32) =
        let p = map s a
        let q = map s b
        struct (min p q, abs (q - p))

    /// Domain units per pixel; on a warped scale the average over the length.
    let perPixel (s: Scale) : float =
        let px = abs (float (s.R1 - s.R0))
        if px = 0.0 then 0.0 else abs (s.D1 - s.D0) / px

    /// The same scale over another domain or another length.
    let withDomain (d0: float) (d1: float) (s: Scale) : Scale = { s with D0 = d0; D1 = d1 }
    let withRange (r0: float32) (r1: float32) (s: Scale) : Scale = { s with R0 = r0; R1 = r1 }

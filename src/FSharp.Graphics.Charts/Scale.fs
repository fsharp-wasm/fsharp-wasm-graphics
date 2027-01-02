namespace FSharp.Graphics.Charts

open System
open FSharp.Math

/// A linear scale of FSharp.Math, under the name the charts' callers know.
module Linear =
    let create (d0: float) (d1: float) (r0: float32) (r1: float32) : Scale = Scale.create Warp.Linear d0 d1 r0 r1
    let map (s: Scale) (d: float) : float32 = Scale.map s d
    let invert (s: Scale) (px: float32) : float = Scale.invert s px
    let perPixel (s: Scale) : float = Scale.perPixel s

namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core

/// Outlines that the scene graph draws as polygons.
module Poly =
    let degrees (d: float32) : float32 = d * MathF.PI / 180.0f

    /// The outline of a ring sector: the outer arc from `a0` to `a1` (radians), then the inner one back (a wedge when the inner radius is nothing).  Enough points for the curve to look round.
    let arc (cx: float32) (cy: float32) (rIn: float32) (rOut: float32) (a0: float32) (a1: float32) : Vec2[] =
        let sweep = abs (a1 - a0)
        if sweep < 1.0e-4f || rOut <= 0.0f then [||]
        else
            let n = max 2 (min 160 (int (MathF.Ceiling(sweep * rOut / 4.0f))))
            let at (r: float32) (i: int) =
                let a = a0 + (a1 - a0) * float32 i / float32 n
                Vec2.create (cx + MathF.Cos a * r) (cy + MathF.Sin a * r)
            if rIn <= 0.5f then
                Array.append [| Vec2.create cx cy |] (Array.init (n + 1) (at rOut))
            else
                Array.append (Array.init (n + 1) (at rOut)) (Array.init (n + 1) (fun i -> at rIn (n - i)))

    /// A thin circle: the ring of radius `r` and width `w`.
    let circle (cx: float32) (cy: float32) (r: float32) (w: float32) : Vec2[] = arc cx cy (r - w * 0.5f) (r + w * 0.5f) 0.0f (MathF.PI * 2.0f - 0.0002f)

    /// The numbers of a geometry (x, y pairs) as points.
    let points (g: float32[]) (stride: int) : Vec2[] = Array.init (g.Length / stride) (fun i -> Vec2.create g.[i * stride] g.[i * stride + 1])

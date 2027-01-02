namespace FSharp.Graphics.Charts

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene

/// A line or area of samples at regular spacing: sample i is at x = X0 + i * Dx.
type LineSeries = { Name: string; Color: Color; Width: float32; Fill: bool; Data: Pyramid; X0: float; Dx: float }

module Line =
    /// The number of samples per pixel column above which a line is drawn as a band (below, as a ribbon through the samples).
    [<Literal>]
    let DenseAt = 1.5

    /// The sample at or before x, and its value; None outside the data.
    let nearest (s: LineSeries) (x: float) : (int * float32) option =
        let i = int (Math.Round((x - s.X0) / s.Dx))
        if i < 0 || i >= s.Data.Count then None else Some (i, s.Data.[i])

    /// The line inside the plot.  Many samples per pixel: the band between the smallest and largest of each column (what a line through all of them would cover), found by the pyramid in
    /// O(width log n).  Few: the ribbon through the samples, with a dot on each when they are far apart.
    let scene (f: Frame) (s: LineSeries) : Scene =
        let p = f.Plot
        let iL = (f.X.D0 - s.X0) / s.Dx
        let iR = (f.X.D1 - s.X0) / s.Dx
        let cols = max 1 (int p.W)
        let step = (iR - iL) / float cols
        let colW = p.W / float32 cols
        let half = s.Width * 0.5f
        let baseline = p.Y + p.H
        let fill (pts: Vec2[]) (alpha: float32) = Parts.polygon (Geometry.area pts baseline) (Color.withAlpha alpha s.Color)
        let scene =
            if step >= DenseAt then
                let lo = Array.zeroCreate<float32> cols
                let hi = Array.zeroCreate<float32> cols
                s.Data.Columns(iL, step, cols, lo, hi)
                let top = Array.zeroCreate<float32> cols
                let bottom = Array.zeroCreate<float32> cols
                let mutable first = -1
                let mutable last = -1
                for c in 0 .. cols - 1 do
                    if hi.[c] >= lo.[c] then
                        if first < 0 then first <- c
                        last <- c
                        top.[c] <- Linear.map f.Y (float hi.[c]) - half
                        bottom.[c] <- Linear.map f.Y (float lo.[c]) + half
                if first < 0 then Empty
                else
                    let edge = Array.init (last - first + 1) (fun i -> Vec2.create (p.X + (float32 (first + i) + 0.5f) * colW) top.[first + i])
                    Group [ (if s.Fill then fill edge 0.18f else Empty)
                            Parts.polygon (Geometry.band p.X colW first last top bottom) s.Color ]
            else
                let i0 = max 0 (int (Math.Floor iL) - 1)
                let i1 = min (s.Data.Count - 1) (int (Math.Ceiling iR) + 1)
                if i1 <= i0 then Empty
                else
                    let pts = Array.init (i1 - i0 + 1) (fun k -> let i = i0 + k in Vec2.create (Linear.map f.X (s.X0 + float i * s.Dx)) (Linear.map f.Y (float s.Data.[i])))
                    let dots = if float32 pts.Length * 8.0f < p.W && pts.Length <= 400 then [ for q in pts -> Parts.dot q.X q.Y (half + 1.5f) s.Color ] else []
                    Group [ (if s.Fill then fill pts 0.18f else Empty)
                            Parts.polygon (Geometry.ribbon pts s.Width) s.Color
                            Group dots ]
        Scene.Clip(p, scene)

    /// The y range that holds the samples of the x range, with a margin of `pad` of it on both sides.
    let yRange (series: LineSeries list) (x0: float, x1: float) (pad: float) : float * float =
        let span =
            series |> List.fold (fun (acc: Span) s ->
                let l = int (Math.Floor((x0 - s.X0) / s.Dx))
                let r = int (Math.Ceiling((x1 - s.X0) / s.Dx)) + 1
                Span.join acc (s.Data.Range(l, r))) Span.empty
        if Span.isEmpty span then (0.0, 1.0)
        else
            let lo = float span.Lo
            let hi = float span.Hi
            let m = if hi > lo then (hi - lo) * pad else max 1.0 (abs lo * pad)
            (lo - m, hi + m)

/// Open, high, low and close at regular spacing.  High and low are pyramids, so a candle that stands for a thousand of them is a query.
type CandleSeries = { Open: float32[]; Close: float32[]; High: Pyramid; Low: Pyramid; X0: float; Dx: float }

module Candles =
    let scene (th: Theme) (f: Frame) (s: CandleSeries) : Scene =
        let p = f.Plot
        let n = s.High.Count
        let iL = (f.X.D0 - s.X0) / s.Dx
        let iR = (f.X.D1 - s.X0) / s.Dx
        let cols = max 1 (int p.W)
        let perCol = (iR - iL) / float cols
        let y (v: float32) = Linear.map f.Y (float v)
        let candle (x: float32) (bodyW: float32) (o: float32) (c: float32) (hi: float32) (lo: float32) : Scene =
            let color = if c >= o then th.Up else th.Down
            let yo = y o
            let yc = y c
            let top = min yo yc
            let yh = y hi
            let yl = y lo
            Group [ Parts.box (MathF.Round x) yh 1.0f (max 1.0f (yl - yh)) color
                    Parts.box (MathF.Round(x - bodyW * 0.5f)) top (max 1.0f (MathF.Round bodyW)) (max 1.0f (abs (yc - yo))) color ]
        let shapes =
            if perCol <= 1.0 then
                let i0 = max 0 (int (Math.Floor iL))
                let i1 = min (n - 1) (int (Math.Ceiling iR))
                let slot = p.W / float32 (iR - iL)
                [ for i in i0 .. i1 ->
                    candle (Linear.map f.X (s.X0 + (float i + 0.5) * s.Dx)) (slot * 0.7f) s.Open.[i] s.Close.[i] s.High.[i] s.Low.[i] ]
            else
                [ for c in 0 .. cols - 1 do
                    let a = int (Math.Floor(iL + float c * perCol))
                    let b = max (a + 1) (int (Math.Floor(iL + float (c + 1) * perCol)))
                    if a >= 0 && a < n then
                        let b = min n b
                        yield candle (p.X + float32 c + 0.5f) 1.0f s.Open.[a] s.Close.[b - 1] (s.High.Range(a, b).Hi) (s.Low.Range(a, b).Lo) ]
        Scene.Clip(p, Group shapes)

/// Bars over named categories.
module Bars =
    /// One bar per item from zero up (or down) to its value; the names are under them (`Axis.names`).  `Frame.X` is not used: the categories share the plot's width.
    let scene (th: Theme) (f: Frame) (items: (string * float32) array) (colors: Color[]) : Scene =
        let p = f.Plot
        let n = max 1 items.Length
        let slot = p.W / float32 n
        let zero = Linear.map f.Y 0.0
        Group [ for i in 0 .. items.Length - 1 do
                    let (_, v) = items.[i]
                    let x = p.X + slot * float32 i + slot * 0.15f
                    let yv = Linear.map f.Y (float v)
                    let top = min yv zero
                    yield Scene.Clip(p, Shape(Shapes.roundedRect (Rect.create x top (slot * 0.7f) (max 1.0f (abs (yv - zero)))) (CornerRadius.create 4.0f 4.0f 0.0f 0.0f) (Solid colors.[i % colors.Length])))
                yield Axis.names Axis.estimate th p (f.Size.Y - p.Y - p.H) slot (Array.map fst items) ]

/// A density map of a grid of points: the cells of the plot, each as dark or as light as the points in it.
module Heatmap =
    /// `levels` colours from nothing (transparent) through the ramp's stops.
    let ramp (levels: int) : Color[] =
        let stops = [| 0x0E1B3D; 0x2A1F70; 0x6A2390; 0xB8307C; 0xEE6350; 0xFDB84A; 0xFCF4A8 |] |> Array.map (fun h -> Color.hex (uint32 h))
        Array.init levels (fun i ->
            if i = 0 then Color.Transparent
            else
                let t = float32 (i - 1) / float32 (max 1 (levels - 2)) * float32 (stops.Length - 1)
                let k = min (stops.Length - 2) (int t)
                let u = t - float32 k
                let a = stops.[k]
                let b = stops.[k + 1]
                let mix (x: uint8) (y: uint8) = uint8 (float32 x + (float32 y - float32 x) * u + 0.5f)
                Color.rgb (mix a.R b.R) (mix a.G b.G) (mix a.B b.B))

    /// The map of `grid` as the plot shows it, in cells of `cell` pixels (a whole number, so that neighbours meet).  Returns the shapes, one per run of equal colour in a row.
    let scene (f: Frame) (grid: DensityGrid) (cell: int) (colors: Color[]) : Scene list =
        let p = f.Plot
        let cols = max 1 (int p.W / cell)
        let rows = max 1 (int p.H / cell)
        let dens = Array.zeroCreate<float32> (cols * rows)
        let best = grid.Window(f.X.D0, f.X.D1, f.Y.D0, f.Y.D1, cols, rows, dens)
        let lv = Array.zeroCreate<int> (cols * rows)
        Heat.levels colors.Length best dens (cols * rows) lv
        let c = float32 cell
        let out = ResizeArray<Scene>()
        Heat.runs lv cols rows (fun r col len level -> out.Add(Parts.box (p.X + float32 col * c) (p.Y + float32 r * c) (float32 len * c) c colors.[level]))
        List.ofSeq out

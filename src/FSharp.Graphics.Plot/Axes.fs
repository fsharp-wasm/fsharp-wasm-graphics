namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// The space of a cartesian chart: where its plot is, which way the categories run, and three scales: the category axis or x (0), the value axis (1) and the secondary value axis (2).
/// `Domains` holds the ends of each: x0 x1 y0 y1 z0 z1.  The domains are what a change animates, so every pixel is computed from them.
type Space =
    { Plot: Rect
      Horizontal: bool
      Scales: AxisScale[]
      Domains: float[] }

module Space =
    /// Where a value lies on its domain.  A log axis falls back to linear over a domain that has no logarithm, and puts what is not above zero (the foot of a bar) at its start.
    let private norm (scale: AxisScale) (lo: float) (hi: float) (v: float) : float =
        match scale with
        | LogScale when lo > 0.0 && hi > 0.0 && lo <> hi -> if v <= 0.0 then 0.0 else Warp.fraction Warp.Log lo hi v
        | _ -> Warp.fraction Warp.Linear lo hi v

    /// The pixel of a value along axis `a`: across the plot for the category axis (or x), up the plot for the values (across it when the chart is horizontal).
    let along (s: Space) (a: int) (v: float) : float32 =
        let t = float32 (norm s.Scales.[a] s.Domains.[2 * a] s.Domains.[2 * a + 1] v)
        if a = 0 then (if s.Horizontal then s.Plot.Y + t * s.Plot.H else s.Plot.X + t * s.Plot.W)
        elif s.Horizontal then s.Plot.X + t * s.Plot.W
        else s.Plot.Y + s.Plot.H - t * s.Plot.H

    /// The point at category position (or x) `c` and value `v` of value axis `a`.
    let point (s: Space) (a: int) (c: float) (v: float) : Vec2 =
        if s.Horizontal then Vec2.create (along s a v) (along s 0 c) else Vec2.create (along s 0 c) (along s a v)

    /// The pixels one unit of the category axis takes.
    let band (s: Space) : float32 =
        let span = s.Domains.[1] - s.Domains.[0]
        if span = 0.0 then 0.0f else (if s.Horizontal then s.Plot.H else s.Plot.W) / float32 span

    /// A box from category position `c0` to `c1` and value `v0` to `v1`, as the numbers of a `RectMark`.
    let box (s: Space) (a: int) (c0: float) (c1: float) (v0: float) (v1: float) : float32[] =
        let p = along s 0 c0
        let q = along s 0 c1
        let m = along s a v0
        let n = along s a v1
        let cl = min p q
        let cw = abs (q - p)
        let vl = min m n
        let vw = abs (n - m)
        if s.Horizontal then [| vl; cl; vw; cw |] else [| cl; vl; cw; vw |]

/// Ticks, and where their labels go.
module Axes =
    /// One tick of an axis: its value, its text ("" for a minor one) and whether it is a major one.
    [<Struct>]
    type Tick = { Value: float; Text: string; Major: bool }

    let ticks (scale: AxisScale) (lo: float) (hi: float) (count: int) (format: (float -> float -> string) option) : Tick[] =
        match scale with
        | LogScale ->
            if lo > 0.0 && hi > lo then Log.ticks lo hi |> Array.map (fun (v, major) -> { Value = v; Text = (if major then Log.label v else ""); Major = major })
            else [||]
        | TimeScale ->
            let step = Time.step lo hi count
            let values = Time.values lo hi step
            Array.map2 (fun v text -> { Value = v; Text = text; Major = true }) values (Time.labels step values)
        | LinearScale ->
            let step = Ticks.step lo hi count
            Ticks.values lo hi step
            |> Array.map (fun v -> { Value = v; Text = (match format with Some f -> f step v | None -> Format.tick step v); Major = true })

    /// How wide a text is, about: the font has no metrics here, so this is the width of an average glyph.
    /// The width of a text at a size: an estimate that errs on the wide side, because a box that is too narrow wraps its text and loses the end of it.
    let textWidthAt (size: float32) (s: string) : float32 = float32 s.Length * size * 0.6f

    let textWidth (th: Theme) (s: string) : float32 = float32 s.Length * th.TextPx * 0.58f

    /// The nicest domain around [lo, hi]: its ends are ticks.
    let nice (scale: AxisScale) (lo: float) (hi: float) (count: int) : float * float =
        match scale with
        | LogScale ->
            let lo = if lo > 0.0 then lo else 1.0
            let hi = if hi > lo then hi else lo * 10.0
            (Math.Pow(10.0, Math.Floor(Math.Log10 lo)), Math.Pow(10.0, Math.Ceiling(Math.Log10 hi)))
        | TimeScale -> if hi > lo then (lo, hi) else (lo - 1.0, hi + 1.0)
        | LinearScale ->
            if Double.IsNaN lo || Double.IsNaN hi then (0.0, 1.0)
            elif hi = lo then (let d = (if lo = 0.0 then 1.0 else abs lo * 0.5) in (lo - d, hi + d))
            else
                let step = Ticks.step lo hi count
                (Math.Floor(lo / step + 1.0e-9) * step, Math.Ceiling(hi / step - 1.0e-9) * step)

    /// A label that fits in `px` pixels: cut and ended by an ellipsis.
    let fit (th: Theme) (px: float32) (s: string) : string =
        let room = int (px / (th.TextPx * 0.58f))
        if s.Length <= room then s elif room <= 1 then "" else s.Substring(0, room - 1) + "…"

    let private hairline (x: float32) (y: float32) (w: float32) (h: float32) (c: Color) : Scene = Parts.box x y w h c

    /// The width the names of horizontal bars get beside them: what the longest needs, within reason.  The margin and the labels both ask here.  `textWidth` is the mean of
    /// the letters, and a name of wide ones ("Numeracy") needs more: a label that is a little too narrow breaks and loses its end.
    let private categoryRoom (th: Theme) (cats: string[]) : float32 =
        cats |> Array.fold (fun m c -> max m (min 160.0f (textWidth th c * 1.2f + 4.0f))) 0.0f

    /// The tick labels and grid lines of axis `a`: its place is `side`: 0 left, 1 right, 2 bottom, 3 top.
    let private tickAxis (th: Theme) (s: Space) (a: int) (side: int) (grid: bool) (format: (float -> float -> string) option) : Scene =
        let p = s.Plot
        let lo = s.Domains.[2 * a]
        let hi = s.Domains.[2 * a + 1]
        let vertical = side >= 2
        let count = max 2 (int ((if vertical then p.W / 96.0f else p.H / 44.0f)))
        let ts = ticks s.Scales.[a] lo hi count format
        Group [ for t in ts do
                    let px = MathF.Round(Space.along s a t.Value)
                    if grid then
                        yield (if vertical then hairline px p.Y 1.0f p.H (if t.Major then th.Grid else Color.withAlpha 0.4f th.Grid)
                               else hairline p.X px p.W 1.0f (if t.Major then th.Grid else Color.withAlpha 0.4f th.Grid))
                    if t.Text <> "" then
                        yield (match side with
                               | 0 -> Parts.text th th.TextPx th.Muted TextAlign.Right (p.X - 84.0f) (px - th.TextPx * 0.8f) 76.0f t.Text
                               | 1 -> Parts.text th th.TextPx th.Muted TextAlign.Left (p.X + p.W + 8.0f) (px - th.TextPx * 0.8f) 76.0f t.Text
                               | 2 -> Parts.text th th.TextPx th.Muted TextAlign.Center (px - 40.0f) (p.Y + p.H + 6.0f) 80.0f t.Text
                               | _ -> Parts.text th th.TextPx th.Muted TextAlign.Center (px - 40.0f) (p.Y - th.TextPx * 1.8f) 80.0f t.Text) ]

    /// Names of the categories along the category axis, thinned when they would run into each other.
    let private categoryAxis (th: Theme) (s: Space) (cats: string[]) : Scene =
        let p = s.Plot
        let n = cats.Length
        if n = 0 then Empty
        else
            let band = Space.band s
            if s.Horizontal then
                let room = categoryRoom th cats
                Group [ for i in 0 .. n - 1 ->
                            let y = Space.along s 0 (float i + 0.5)
                            Parts.text th th.TextPx th.Muted TextAlign.Right (p.X - room - 8.0f) (y - th.TextPx * 0.8f) room (fit th room cats.[i]) ]
            else
                let widest = cats |> Array.fold (fun m c -> max m (textWidth th c)) 0.0f
                let skip = max 1 (int (MathF.Ceiling((widest + 8.0f) / max 1.0f band)))
                Group [ for i in 0 .. skip .. n - 1 ->
                            let x = Space.along s 0 (float i + 0.5)
                            let w = max 24.0f (band * float32 skip)
                            Parts.text th th.TextPx th.Muted TextAlign.Center (x - w * 0.5f) (p.Y + p.H + 6.0f) w (fit th w cats.[i]) ]

    let private title (th: Theme) (s: string) (x: float32) (y: float32) (w: float32) (turn: float32) : Scene =
        if s = "" then Empty
        else
            let t = Parts.text th th.TextPx th.Text TextAlign.Center (x - w * 0.5f) (y - th.TextPx * 0.8f) w s
            if turn = 0.0f then t else Scene.rotate turn (Vec2.create x y) t

    /// How much room the labels of the axes need around the plot: left, right, bottom, top.
    let margins (th: Theme) (spec: Spec) (cats: string[]) (numericX: bool) (hasY2: bool) (domains: float[]) (scales: AxisScale[]) : float32[] =
        let valueWidth (a: int) (fmt: (float -> float -> string) option) : float32 =
            let ts = ticks scales.[a] domains.[2 * a] domains.[2 * a + 1] 6 fmt
            (ts |> Array.fold (fun m t -> max m (textWidth th t.Text)) 0.0f) + 16.0f
        let catWidth = categoryRoom th cats + 16.0f
        let left =
            (if spec.Horizontal then catWidth else valueWidth 1 spec.Y.Format)
            + (if (if spec.Horizontal then spec.X.Title else spec.Y.Title) <> "" then th.TextPx * 1.8f else 0.0f)
        let right = (if hasY2 then valueWidth 2 spec.Y2.Format + (if spec.Y2.Title <> "" then th.TextPx * 1.8f else 0.0f) else 12.0f)
        let bottom = th.TextPx * 2.4f + (if (if spec.Horizontal then spec.Y.Title else spec.X.Title) <> "" then th.TextPx * 1.8f else 0.0f)
        [| left; right; bottom; 8.0f |]

    /// Whether an annotation reaches into the plot. A limit beyond the axis is out of sight: painted anyway, it would lie over the labels and the legend around the plot.
    let inPlot (s: Space) (numericX: bool) (a: Annotation) : bool =
        let p = s.Plot
        let within (lo: float32) (hi: float32) (v: float32) = v >= lo - 0.5f && v <= hi + 0.5f
        match a with
        | HLine(v, _, _) -> within p.Y (p.Y + p.H) (Space.along s 1 v)
        | VLine(v, _, _) -> numericX && within p.X (p.X + p.W) (Space.along s 0 v)
        | YBand(lo, hi, _) ->
            let a = Space.along s 1 lo
            let b = Space.along s 1 hi
            min a b < p.Y + p.H && max a b > p.Y

    /// The plot's background, its grid, the labels of its axes and the annotations: all that stands behind the marks of a cartesian chart.
    let chrome (th: Theme) (spec: Spec) (cats: string[]) (numericX: bool) (hasY2: bool) (s: Space) : Scene =
        let p = s.Plot
        let valueSide = if s.Horizontal then 2 else 0
        let secondSide = if s.Horizontal then 3 else 1
        // lying down, the values run along the bottom and the categories down the left
        let bottomTitle = if s.Horizontal then spec.Y.Title else spec.X.Title
        let leftTitle = if s.Horizontal then spec.X.Title else spec.Y.Title
        let annotation (a: Annotation) : Scene =
            if s.Horizontal || not (inPlot s numericX a) then Empty
            else
                match a with
                | HLine(v, _, c) -> Parts.box p.X (MathF.Round(Space.along s 1 v)) p.W 1.0f c
                | VLine(v, _, c) -> Parts.box (MathF.Round(Space.along s 0 v)) p.Y 1.0f p.H c
                | YBand(lo, hi, c) ->
                    // a band that reaches past the axis is cut at the plot's edge
                    let a = Space.along s 1 lo
                    let b = Space.along s 1 hi
                    let top = max p.Y (min a b)
                    Parts.box p.X top p.W (min (p.Y + p.H) (max a b) - top) (Color.withAlpha 0.16f c)
        Group [ Parts.box p.X p.Y p.W p.H th.Plot
                (if numericX && not s.Horizontal then tickAxis th s 0 2 spec.X.Grid spec.X.Format else Empty)
                tickAxis th s 1 valueSide spec.Y.Grid spec.Y.Format
                (if hasY2 then tickAxis th s 2 secondSide false spec.Y2.Format else Empty)
                (if numericX then Empty else categoryAxis th s cats)
                Group [ for a in spec.Annotations -> annotation a ]
                Parts.box p.X (p.Y + p.H) p.W 1.0f th.Axis
                Parts.box p.X p.Y 1.0f p.H th.Axis
                title th bottomTitle (p.X + p.W * 0.5f) (p.Y + p.H + th.TextPx * 3.4f) p.W 0.0f
                title th leftTitle (th.TextPx * 0.9f) (p.Y + p.H * 0.5f) p.H -90.0f ]

    /// The labels of the annotations, for the front of the chart: on a small backing, so that they read over a bar, and kept inside the plot.
    let front (th: Theme) (spec: Spec) (numericX: bool) (s: Space) : Scene =
        let p = s.Plot
        let tag (right: bool) (x: float32) (y: float32) (c: Color) (label: string) : Scene =
            let w = textWidthAt th.TextPx label + 14.0f
            let h = th.TextPx * 1.7f
            let left = max p.X (min (p.X + p.W - w) (if right then x - w else x))
            let y = max p.Y (min (p.Y + p.H - h) y)
            Group [ Shape(Shapes.rectFull (Rect.create left y w h, CornerRadius.all 4.0f, Solid(Color.withAlpha 0.92f th.Background), Some(Stroke.solid (Color.withAlpha 0.6f c) 1.0f), None))
                    Parts.text th th.TextPx c TextAlign.Center left (y + th.TextPx * 0.1f) w label ]
        let label (a: Annotation) : Scene =
            if s.Horizontal || not (inPlot s numericX a) then Empty
            else
                match a with
                | HLine(v, text, c) when text <> "" -> tag true (p.X + p.W - 6.0f) (MathF.Round(Space.along s 1 v) - th.TextPx * 1.9f) c text
                | VLine(v, text, c) when text <> "" && numericX -> tag false (MathF.Round(Space.along s 0 v) + 5.0f) (p.Y + 4.0f) c text
                | _ -> Empty
        Group [ for a in spec.Annotations -> label a ]

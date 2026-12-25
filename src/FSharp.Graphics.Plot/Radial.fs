namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// Charts around a centre: pie, donut, polar area, radar and gauge (one ring a series).
module internal Radial =

    /// Dark text on a light colour, light text on a dark one.
    let ink (th: Theme) (c: Color) : Color =
        let lum = (0.299f * float32 c.R + 0.587f * float32 c.G + 0.114f * float32 c.B) / 255.0f
        if lum > 0.6f then Color.hex 0x0F172Au else Color.hex 0xF8FAFCu

    let private finite (v: float) = not (Double.IsNaN v || Double.IsInfinity v)
    let private positive (v: float) = if finite v && v > 0.0 then v else 0.0

    let private sliceName (spec: Spec) (i: int) : string = Cartesian.catName spec i

    /// The slices of a series: name, colour, whether they are on.
    let private sliceItems (th: Theme) (view: View) (spec: Spec) (s: Series) : (string * Color * bool)[] =
        Array.init s.Ys.Length (fun i -> (sliceName spec i, Page.colour th i, not (View.isHidden view (sliceName spec i))))

    let private centre (inner: Rect) : float32 * float32 * float32 =
        let r = (min inner.W inner.H) * 0.5f - 12.0f
        (inner.X + inner.W * 0.5f, inner.Y + inner.H * 0.5f, max 20.0f r)

    let private label (key: string) (x: float32) (y: float32) (text: string) (size: float32) (color: Color) (order: int) : Mark =
        { Mark.make key LabelMark [| x; y |] color with Size = size; Text = text; Order = order }

    // ---- pie, donut, polar area ----------------------------------------------------------------------------------------------------------

    let slices (spec: Spec) (view: View) (s: Series) : Plan =
        let th = view.Theme
        let items = sliceItems th view spec s
        let (inner, legend) = Page.layout th spec view.Size items
        let (cx, cy, r) = centre inner
        let n = s.Ys.Length
        let on i = (let (_, _, o) = items.[i] in o)
        let value i = if on i then positive s.Ys.[i] else 0.0
        let total = Seq.sum (Seq.init n value)
        let polar = s.Kind = PolarChart
        let maxV = Seq.max (Seq.append [ 0.0 ] (Seq.init n value))
        let start = Poly.degrees spec.Start
        let sweep = Poly.degrees spec.Sweep
        let hole = if s.Kind = DonutChart then spec.Hole else 0.0f
        let marks = ResizeArray<Mark>()
        let mutable acc = 0.0
        for i in 0 .. n - 1 do
            let v = value i
            if v > 0.0 then
                let name = sliceName spec i
                let (a0, a1) =
                    if polar then (start + sweep * float32 i / float32 n, start + sweep * float32 (i + 1) / float32 n)
                    else (start + sweep * float32 (acc / total), start + sweep * float32 ((acc + v) / total))
                acc <- acc + v
                let rOut = if polar then r * float32 (v / maxV) else r
                let rIn = r * hole
                let color = Page.colour th i
                let tip = { Title = s.Name; Name = name; Value = Fmt.value v + (if polar then "" else " · " + Fmt.percent (v / total * 100.0)) }
                let m = { Mark.make ("slice/" + name) ArcMark [| cx; cy; rIn; rOut; a0; a1 |] color with Origin = [| cx; cy; rIn; (if polar then 0.0f else rOut); (if polar then a0 else start); (if polar then a1 else start) |]; Order = i }
                marks.Add { m with Tip = tip }
                let share = v / total
                if s.Labels && (polar || share >= 0.05) then
                    let mid = (a0 + a1) * 0.5f
                    let rr = if polar then rOut * 0.6f else (rIn + rOut) * 0.5f + (if hole = 0.0f then rOut * 0.1f else 0.0f)
                    marks.Add { label ("slice/" + name + "/label") (cx + MathF.Cos mid * rr) (cy + MathF.Sin mid * rr) (if polar then Fmt.value v else Fmt.percent (share * 100.0)) th.TextPx (ink th color) i with Origin = [| cx; cy |] }
        if s.Kind = DonutChart && total > 0.0 then
            marks.Add(label "donut/total" cx cy (Fmt.value total) (th.TextPx * 2.2f) th.Text n)
            marks.Add(label "donut/caption" cx (cy + th.TextPx * 1.9f) s.Name th.TextPx th.Muted n)
        let chrome (d: float[]) : Scene =
            if not polar || maxV <= 0.0 then Empty
            else
                let hi = d.[1]
                let rings = Axes.ticks LinearScale 0.0 hi 4 None |> Array.filter (fun t -> t.Value > 0.0 && t.Value <= hi)
                Group [ for t in rings ->
                            let rr = r * float32 (t.Value / hi)
                            Group [ Parts.polygon (Poly.circle cx cy rr 1.0f) th.Grid
                                    Parts.text th th.TextPx th.Muted TextAlign.Left (cx + 4.0f) (cy - rr - th.TextPx * 1.5f) 80.0f t.Text ] ]
        { Head = Describe.head spec; View = view; Plot = inner; Legend = legend
          Target = { Marks = marks.ToArray(); Domains = [| 0.0; maxV |] }
          Chrome = chrome; Front = (fun _ -> Empty); Pick = Nearest }

    // ---- radar ----------------------------------------------------------------------------------------------------------------------------

    let radar (spec: Spec) (view: View) (all: (int * Series)[]) : Plan =
        let th = view.Theme
        let shown = all |> Array.filter (fun (_, s) -> not (View.isHidden view s.Name))
        let items = all |> Array.map (fun (i, s) -> (s.Name, (match s.Color with Some c -> c | None -> Page.colour th i), not (View.isHidden view s.Name)))
        let (inner, legend) = Page.layout th spec view.Size items
        let n = max 3 (max spec.Categories.Length (shown |> Array.fold (fun m (_, s) -> max m s.Ys.Length) 0))
        let (cx, cy, r0) = centre inner
        let r = r0 - th.TextPx * 1.6f
        let hi = shown |> Array.fold (fun m (_, s) -> s.Ys |> Array.fold (fun a v -> if finite v then max a v else a) m) 0.0
        let (lo, hi) = Axes.nice LinearScale (match spec.Y.Min with Some v -> v | None -> 0.0) (match spec.Y.Max with Some v -> v | None -> hi) 4
        let start = Poly.degrees spec.Start
        let angle i = start + MathF.PI * 2.0f * float32 i / float32 n
        let marks = ResizeArray<Mark>()
        for (idx, s) in shown do
            let color = match s.Color with Some c -> c | None -> Page.colour th idx
            let pts =
                Array.init n (fun i ->
                    let v = if i < s.Ys.Length && finite s.Ys.[i] then s.Ys.[i] else lo
                    let rr = r * float32 ((v - lo) / (if hi = lo then 1.0 else hi - lo))
                    Vec2.create (cx + MathF.Cos (angle i) * rr) (cy + MathF.Sin (angle i) * rr))
            let geo = Array.init (n * 2) (fun j -> if j % 2 = 0 then pts.[j / 2].X else pts.[j / 2].Y)
            let origin = Array.init (n * 2) (fun j -> if j % 2 = 0 then cx else cy)
            marks.Add { Mark.make ("radar/" + s.Name + "/area") PolyMark geo color with Origin = origin; Alpha = 0.3f }
            let ring = Array.append geo [| geo.[0]; geo.[1] |]
            let ringOrigin = Array.append origin [| cx; cy |]
            marks.Add { Mark.make ("radar/" + s.Name + "/line") LineMark ring color with Origin = ringOrigin; Size = s.Width }
            for i in 0 .. n - 1 do
                let v = if i < s.Ys.Length then s.Ys.[i] else nan
                let tip = { Title = Cartesian.catName spec i; Name = s.Name; Value = Fmt.value v }
                marks.Add { Mark.make ("radar/" + s.Name + "/" + string i) DotMark [| pts.[i].X; pts.[i].Y; 3.6f |] color with Origin = [| cx; cy; 0.0f |]; Order = i; Cluster = i; Tip = tip }
        let chrome (d: float[]) : Scene =
            let rings = Axes.ticks LinearScale d.[0] d.[1] 4 None |> Array.filter (fun t -> t.Value > d.[0])
            let ringPts (rr: float32) = Array.init (n + 1) (fun i -> Vec2.create (cx + MathF.Cos (angle i) * rr) (cy + MathF.Sin (angle i) * rr))
            Group [ for t in rings ->
                        let rr = r * float32 ((t.Value - d.[0]) / (if d.[1] = d.[0] then 1.0 else d.[1] - d.[0]))
                        Group [ Parts.polygon (Geometry.ribbon (ringPts rr) 1.0f) th.Grid
                                Parts.text th th.TextPx th.Muted TextAlign.Left (cx + 4.0f) (cy - rr - th.TextPx * 1.5f) 80.0f t.Text ]
                    for i in 0 .. n - 1 ->
                        let a = angle i
                        let tip = Vec2.create (cx + MathF.Cos a * r) (cy + MathF.Sin a * r)
                        let out = Vec2.create (cx + MathF.Cos a * (r + th.TextPx * 1.4f)) (cy + MathF.Sin a * (r + th.TextPx * 1.4f))
                        Group [ Parts.polygon (Geometry.ribbon [| Vec2.create cx cy; tip |] 1.0f) th.Grid
                                Parts.text th th.TextPx th.Text TextAlign.Center (out.X - 50.0f) (out.Y - th.TextPx * 0.8f) 100.0f (Axes.fit th 100.0f (Cartesian.catName spec i)) ] ]
        { Head = Describe.head spec; View = view; Plot = inner; Legend = legend
          Target = { Marks = marks.ToArray(); Domains = [| lo; hi |] }
          Chrome = chrome; Front = (fun _ -> Empty); Pick = Nearest }

    // ---- gauge ----------------------------------------------------------------------------------------------------------------------------

    /// One ring a series, outermost first: the track, and the arc up to the value.
    let gauge (spec: Spec) (view: View) (all: (int * Series)[]) : Plan =
        let th = view.Theme
        let shown = all |> Array.filter (fun (_, s) -> not (View.isHidden view s.Name))
        let items = all |> Array.map (fun (i, s) -> (s.Name, (match s.Color with Some c -> c | None -> Page.colour th i), not (View.isHidden view s.Name)))
        let (inner, legend) = Page.layout th spec view.Size items
        let (cx, cy, r) = centre inner
        let lo = match spec.Y.Min with Some v -> v | None -> 0.0
        let hi = match spec.Y.Max with Some v -> v | None -> 100.0
        let start = Poly.degrees spec.Start
        let sweep = Poly.degrees spec.Sweep
        let count = max 1 shown.Length
        let thick = min (r * 0.28f) (r / float32 count * 0.62f)
        let gap = if count = 1 then 0.0f else (r - thick * float32 count) / float32 count
        let marks = ResizeArray<Mark>()
        shown |> Array.iteri (fun k (idx, s) ->
            let color = match s.Color with Some c -> c | None -> Page.colour th idx
            let v = if s.Ys.Length > 0 && finite s.Ys.[0] then s.Ys.[0] else lo
            let f = float32 (max 0.0 (min 1.0 ((v - lo) / (if hi = lo then 1.0 else hi - lo))))
            let rOut = r - float32 k * (thick + gap)
            let rIn = rOut - thick
            marks.Add { Mark.make ("gauge/" + s.Name + "/track") ArcMark [| cx; cy; rIn; rOut; start; start + sweep |] (Color.withAlpha 0.22f th.Muted) with Order = k }
            let tip = { Title = s.Name; Name = s.Name; Value = Fmt.value v + " / " + Fmt.value hi }
            let arc = { Mark.make ("gauge/" + s.Name + "/value") ArcMark [| cx; cy; rIn; rOut; start; start + sweep * f |] color with Origin = [| cx; cy; rIn; rOut; start; start |]; Order = k }
            marks.Add { arc with Tip = tip }
            if count = 1 then
                marks.Add(label "gauge/value/text" cx (cy - th.TextPx * 0.2f) (Fmt.value v) (th.TextPx * 2.6f) th.Text 0)
                marks.Add(label "gauge/caption" cx (cy + th.TextPx * 1.9f) s.Name th.TextPx th.Muted 0)
                let a0 = start
                let a1 = start + sweep
                marks.Add(label "gauge/min" (cx + MathF.Cos a0 * (rIn + thick * 0.5f)) (cy + MathF.Sin a0 * (rIn + thick * 0.5f) + th.TextPx * 1.4f) (Fmt.value lo) th.TextPx th.Muted 0)
                marks.Add(label "gauge/max" (cx + MathF.Cos a1 * (rIn + thick * 0.5f)) (cy + MathF.Sin a1 * (rIn + thick * 0.5f) + th.TextPx * 1.4f) (Fmt.value hi) th.TextPx th.Muted 0)
            else
                // rings: each ring's reading at the foot of its start, where nothing else is drawn
                marks.Add(label ("gauge/" + s.Name + "/text") (cx + MathF.Cos start * (rIn + thick * 0.5f)) (cy + MathF.Sin start * (rIn + thick * 0.5f) + th.TextPx * 2.3f) (Fmt.value v) th.TextPx th.Text k))
        { Head = Describe.head spec; View = view; Plot = inner; Legend = legend
          Target = { Marks = marks.ToArray(); Domains = [| lo; hi |] }
          Chrome = (fun _ -> Empty); Front = (fun _ -> Empty); Pick = Nearest }
